//! Generate the Rust data layouts used at dynamically typed joins.

use std::collections::HashMap;
use std::fmt::Write as _;

use crate::ast::{
    Case, Identifier, Literal, PrimitiveType, Statement, Type, TypeKind, argument_order,
};
use crate::engine::SourceStatement;

use super::dispatch::DefinitionId;

struct Constructor {
    owner: Identifier,
    name: Identifier,
    cases: Vec<Case>,
}

pub(super) struct Layouts {
    constructors: Vec<Constructor>,
    definitions: HashMap<DefinitionId, usize>,
}

impl Layouts {
    pub(super) fn collect(units: &[&SourceStatement]) -> Self {
        use Case::{Dative, Genitive, Instrumental, Nominative};

        let mut constructors = [
            ("doğruluk", "doğru", &[][..]),
            ("doğruluk", "yanlış", &[]),
            ("bitim", "bitimlik", &[]),
            ("olasılık", "yokluk", &[]),
            ("olasılık", "varlığı", &[Genitive]),
            ("liste", "boş", &[]),
            ("liste", "eki", &[Genitive, Dative]),
            ("liste", "eki", &[Genitive, Nominative]),
            ("çift", "ikilisi", &[Instrumental, Nominative]),
        ]
        .into_iter()
        .map(|(owner, name, cases)| Constructor {
            owner: Identifier::simple(owner),
            name: Identifier::simple(name),
            cases: cases.to_vec(),
        })
        .collect::<Vec<_>>();
        let mut definitions = HashMap::new();
        for (unit, source) in units.iter().enumerate() {
            let Statement::Type {
                name,
                constructors: entries,
                ..
            } = &source.statement
            else {
                continue;
            };
            for (index, entry) in entries.iter().enumerate() {
                let cases: Vec<_> = entry
                    .fields
                    .iter()
                    .map(|field| field.annotation.case)
                    .collect();
                let tag = constructors
                    .iter()
                    .position(|layout| {
                        layout.owner == name.identifier
                            && layout.name == entry.name.identifier
                            && layout.cases == cases
                    })
                    .unwrap_or_else(|| {
                        let tag = constructors.len();
                        constructors.push(Constructor {
                            owner: name.identifier.clone(),
                            name: entry.name.identifier.clone(),
                            cases,
                        });
                        tag
                    });
                definitions.insert(
                    DefinitionId {
                        unit,
                        constructor: Some(index),
                    },
                    tag,
                );
            }
        }
        Self {
            constructors,
            definitions,
        }
    }

    pub(super) fn tag(&self, definition: DefinitionId) -> usize {
        self.definitions[&definition]
    }

    pub(super) fn construct(&self, tag: usize, arguments: &str) -> String {
        let count = self.constructors[tag].cases.len();
        if count == 0 {
            format!("Datum::C{tag}")
        } else {
            format!("Datum::C{tag}(Rc::new({arguments}.into_array::<{count}>()))")
        }
    }

    pub(super) fn pattern_layouts(
        &self,
        name: &Identifier,
        arguments: &[Case],
    ) -> Vec<(usize, Vec<usize>)> {
        self.constructors
            .iter()
            .enumerate()
            .filter(|(_, layout)| {
                name.matches(&layout.name) && layout.cases.len() == arguments.len()
            })
            .map(|(tag, layout)| {
                let mut order = (0..arguments.len()).collect::<Vec<_>>();
                if arguments.len() > 1
                    && let Some(matched) = argument_order(&layout.cases, arguments)
                {
                    for (field, child) in matched.into_iter().enumerate() {
                        order[child] = field;
                    }
                }
                (tag, order)
            })
            .collect()
    }

    pub(super) fn shape_test(&self, ty: &Type, value: &str) -> String {
        match &ty.kind {
            TypeKind::Variable(_) | TypeKind::Rigid(_) => "true".to_owned(),
            TypeKind::Primitive(kind) => {
                let (variant, _) = primitive_layout(*kind);
                format!("matches!({value}, Datum::{variant}(_))")
            }
            TypeKind::Function(..) => format!("matches!({value}, Datum::Callable(_))"),
            TypeKind::Named(name) => self.named_test(name, value),
            TypeKind::Application(head, parts) => {
                let outer = self.shape_test(head, value);
                let payload = match parts.as_slice() {
                    [element] => {
                        let element = self.shape_test(element, "&node.fields[0]");
                        format!("(!node.cons || node.fields.is_empty() || {element})")
                    }
                    [first, second] => {
                        let first = self.shape_test(first, "&node.fields[0]");
                        let second = self.shape_test(second, "&node.fields[1]");
                        format!("(!node.pair || node.fields.len() != 2 || ({first} && {second}))")
                    }
                    _ => return outer,
                };
                format!("({outer} && ({value}).node().is_none_or(|node| {payload}))")
            }
        }
    }

    fn named_test(&self, name: &Identifier, value: &str) -> String {
        let mut cases = Vec::new();
        if name.qualifiers.is_empty() && name.name.as_ref() == "küme" {
            cases.push(format!("matches!({value}, Datum::Set(_))"));
        }
        if name.qualifiers.is_empty() && name.name.as_ref() == "sözlük" {
            cases.push(format!("matches!({value}, Datum::Dictionary(_))"));
        }
        let tags = self
            .constructors
            .iter()
            .enumerate()
            .filter(|(_, layout)| name.matches(&layout.owner))
            .map(|(tag, layout)| {
                if layout.cases.is_empty() {
                    format!("Datum::C{tag}")
                } else {
                    format!("Datum::C{tag}(_)")
                }
            })
            .collect::<Vec<_>>()
            .join(" | ");
        if !tags.is_empty() {
            cases.push(format!("matches!({value}, {tags})"));
        }
        if cases.is_empty() {
            "false".to_owned()
        } else {
            format!("({})", cases.join(" || "))
        }
    }

    pub(super) fn emit(&self, output: &mut String) {
        output.push_str(
            "#[derive(Clone)]\nenum Datum {\n\
             Integer(Integer), Float(f64), Text(Rc<str>), Character(char),\n\
             Set(Set<Datum>), Dictionary(Dictionary<Datum, Datum>), Callable(Rc<Saved>),\n",
        );
        for (tag, layout) in self.constructors.iter().enumerate() {
            if layout.cases.is_empty() {
                writeln!(output, "C{tag},").unwrap();
            } else {
                writeln!(output, "C{tag}(Rc<[Datum; {}]>),", layout.cases.len()).unwrap();
            }
        }
        output.push_str(
            "}\nstruct Node<'a> { tag: usize, name: &'static str, fields: &'a [Datum], cons: bool, pair: bool, empty: bool }\n\
             impl Datum {\nfn node(&self) -> Option<Node<'_>> {\nmatch self {\n",
        );
        for (tag, layout) in self.constructors.iter().enumerate() {
            let (pattern, fields) = if layout.cases.is_empty() {
                (format!("Self::C{tag}"), "&[]")
            } else {
                (format!("Self::C{tag}(fields)"), "fields.as_ref()")
            };
            writeln!(
                output,
                "{pattern} => Some(Node {{ tag: {tag}, name: {:?}, fields: {fields}, cons: {}, pair: {}, empty: {} }}),",
                layout.name.to_string(), layout.name.name.as_ref() == "eki", layout.name.name.as_ref() == "ikilisi",
                layout.name.name.as_ref() == "boş" && layout.cases.is_empty(),
            ).unwrap();
        }
        output.push_str(
            "_ => None,\n}\n}\n\
             fn boolean(value: bool) -> Self { if value { Self::C0 } else { Self::C1 } }\n\
             fn unit() -> Self { Self::C2 }\n\
             fn optional(value: Option<Self>) -> Self { match value { Some(value) => Self::C4(Rc::new([value])), None => Self::C3 } }\n\
             fn list(values: Vec<Self>) -> Self {\n\
                 values.into_iter().rev().enumerate().fold(Self::C5, |tail, (i, value)| {\n\
                     let fields = Rc::new([value, tail]);\n\
                     if i == 0 { Self::C7(fields) } else { Self::C6(fields) }\n\
                 })\n}\n\
             fn pair(left: Self, right: Self) -> Self { Self::C8(Rc::new([left, right])) }\n}\n\
             impl KipKey for Datum {\nfn kip_key(&self) -> String {\nmatch self {\n\
             Self::Integer(value) => value.kip_key(), Self::Float(value) => value.kip_key(),\n\
             Self::Text(value) => value.kip_key(), Self::Character(value) => value.kip_key(),\n\
             Self::Set(value) => value.kip_key(), Self::Dictionary(value) => value.kip_key(),\n\
             Self::Callable(saved) => primitive_support::function_key(saved.name()),\n\
             _ => { let node = self.node().unwrap(); primitive_support::constructor_key(node.name, node.fields.iter().map(KipKey::kip_key)) }\n\
             }\n}\n}\n",
        );
    }
}

pub(super) fn primitive_layout(kind: PrimitiveType) -> (&'static str, &'static str) {
    match kind {
        PrimitiveType::Integer => ("Integer", "Integer"),
        PrimitiveType::Float => ("Float", "f64"),
        PrimitiveType::String => ("Text", "Rc<str>"),
        PrimitiveType::Character => ("Character", "char"),
    }
}

pub(super) fn literal(value: &Literal) -> String {
    let (variant, _) = primitive_layout(value.primitive_type());
    format!("Datum::{variant}({})", super::emit::literal(value))
}
