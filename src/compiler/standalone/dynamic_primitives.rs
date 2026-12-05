//! Generate monomorphic primitive calls for values whose shape is decided at runtime.

use std::fmt::Write as _;

use crate::ast::{Identifier, Name, Parameter, PrimitiveType, Type, TypeKind};
use crate::typecheck::Term;

use super::{Result, primitive::primitive, unsupported};

pub(super) struct Constructors<'a> {
    pub(super) boolean: &'a str,
    pub(super) unit: &'a str,
    pub(super) optional: &'a str,
    pub(super) list: &'a str,
    pub(super) pair: &'a str,
}

/// Emit a Rust expression for a primitive taking `args: Vec<Datum>`.
/// The caller supplies `source_file` and the invocation's byte offset `site`.
pub(super) fn body(
    name: &Identifier,
    arity: usize,
    constructors: &Constructors<'_>,
) -> Result<String> {
    let spelling = name.to_string();
    let overloads = overloads(&spelling, arity);
    if overloads.is_empty() {
        return Err(unsupported(format!("dynamic primitive {name}/{arity}")));
    }

    let args: Vec<_> = (0..arity).map(|index| format!("arg_{index}")).collect();
    let mut output = format!("match args.into_array::<{arity}>() {{\n");
    for &(shapes, result) in overloads {
        let mut patterns = Vec::with_capacity(arity);
        let mut parameters = Vec::with_capacity(arity);
        for (&shape, arg) in shapes.iter().zip(&args) {
            patterns.push(match shape.variant() {
                Some(variant) => format!("Datum::{variant}({arg})"),
                None => arg.clone(),
            });
            parameters.push(shape.parameter(arg));
        }

        // Primitive operations are selected from the actual argument shapes.
        // The result is promoted separately from its typed Rust representation.
        let value = primitive(name, &args, &parameters, &Term::Generic(0), "site")?;
        let promoted = result.promote(&value, constructors);
        writeln!(output, "[{}] => {promoted},", patterns.join(", ")).unwrap();
    }

    if spelling == "eşitlik" && arity == 2 {
        // The matching-variant arms above handle equality. Remaining literal
        // pairs have unequal types, which the runtime compares as false.
        const LITERAL: &str =
            "Datum::Integer(_) | Datum::Float(_) | Datum::Text(_) | Datum::Character(_)";
        writeln!(
            output,
            "[{LITERAL}, {LITERAL}] => {}(false),",
            constructors.boolean
        )
        .unwrap();
    }
    if !overloads
        .iter()
        .any(|(shapes, _)| shapes.iter().all(|shape| shape.variant().is_none()))
    {
        writeln!(output, "_ => fail_invalid_primitive(site, {spelling:?}),").unwrap();
    }
    output.push_str("}\n");
    Ok(output)
}

#[derive(Clone, Copy)]
enum Input {
    Integer,
    Float,
    Text,
    Character,
    Set,
    Dictionary,
    Datum,
}

impl Input {
    fn variant(self) -> Option<&'static str> {
        Some(match self {
            Self::Integer => "Integer",
            Self::Float => "Float",
            Self::Text => "Text",
            Self::Character => "Character",
            Self::Set => "Set",
            Self::Dictionary => "Dictionary",
            Self::Datum => return None,
        })
    }

    fn parameter(self, arg: &str) -> Parameter {
        let kind = match self {
            Self::Integer => TypeKind::Primitive(PrimitiveType::Integer),
            Self::Float => TypeKind::Primitive(PrimitiveType::Float),
            Self::Text => TypeKind::Primitive(PrimitiveType::String),
            Self::Character => TypeKind::Primitive(PrimitiveType::Character),
            Self::Set => TypeKind::Named(Identifier::simple("küme")),
            Self::Dictionary => TypeKind::Named(Identifier::simple("sözlük")),
            Self::Datum => TypeKind::Variable(Identifier::simple("değer")),
        };
        Parameter {
            name: Name {
                identifier: Identifier::simple(arg),
                annotation: Default::default(),
            },
            ty: Type {
                kind,
                annotation: Default::default(),
            },
            callable_label: None,
        }
    }

    fn promote(self, value: &str) -> String {
        match self.variant() {
            Some(variant) => format!("Datum::{variant}({value})"),
            None => value.to_owned(),
        }
    }
}

#[derive(Clone, Copy)]
enum Output {
    Value(Input),
    Boolean,
    Unit,
    Optional(Input),
    List(Input),
    ListOfPairs,
}

impl Output {
    fn promote(self, value: &str, constructors: &Constructors<'_>) -> String {
        match self {
            Self::Value(kind) => kind.promote(value),
            Self::Boolean => format!("{}({value})", constructors.boolean),
            Self::Unit => format!("{{ {value}; {}() }}", constructors.unit),
            Self::Optional(kind) => {
                let values = match kind.variant() {
                    Some(variant) => format!("({value}).map(Datum::{variant})"),
                    None => value.to_owned(),
                };
                format!("{}({values})", constructors.optional)
            }
            Self::List(kind) => {
                let values = format!("({value}).into_iter()");
                let values = match kind.variant() {
                    Some(variant) => format!("{values}.map(Datum::{variant})"),
                    None => values,
                };
                format!("{}({values}.collect())", constructors.list)
            }
            Self::ListOfPairs => format!(
                "{}(({value}).into_iter().map(|(key, value)| {}(key, value)).collect())",
                constructors.list, constructors.pair,
            ),
        }
    }
}

type Overload = (&'static [Input], Output);

fn overloads(name: &str, arity: usize) -> &'static [Overload] {
    use Input::{Character, Datum, Dictionary, Float, Integer, Set, Text};
    use Output::{Boolean, List, ListOfPairs, Optional, Unit, Value};

    match (name, arity) {
        ("yaz", 1) => &[
            (&[Integer], Unit),
            (&[Float], Unit),
            (&[Text], Unit),
            (&[Character], Unit),
        ],
        ("yaz", 2) => &[(&[Text, Text], Boolean)],
        ("oku", 0) => &[(&[], Value(Text))],
        ("oku" | "çevreden-oku", 1) => &[(&[Text], Optional(Text))],
        ("argüman-oku", 0) => &[(&[], List(Text))],
        ("dur", 0) => &[(&[], Unit)],
        ("sayı-çek", 2) => &[(&[Integer, Integer], Value(Integer))],
        ("toplam" | "fark" | "çarpım" | "bölüm" | "kalan", 2) => &[
            (&[Integer, Integer], Value(Integer)),
            (&[Float, Float], Value(Float)),
        ],
        ("eşitlik", 2) => &[
            (&[Integer, Integer], Boolean),
            (&[Float, Float], Boolean),
            (&[Text, Text], Boolean),
            (&[Character, Character], Boolean),
        ],
        ("küçüklük" | "küçük-eşitlik" | "büyüklük" | "büyük-eşitlik", 2) => {
            &[(&[Integer, Integer], Boolean), (&[Float, Float], Boolean)]
        }
        ("karekök", 1) => &[(&[Float], Value(Float))],
        ("taban" | "tavan", 1) => &[(&[Float], Value(Integer))],
        ("uzunluk", 1) => &[(&[Text], Value(Integer))],
        ("birleşim", 2) => &[
            (&[Text, Text], Value(Text)),
            (&[Set, Set], Value(Set)),
            (&[Dictionary, Dictionary], Value(Dictionary)),
        ],
        ("ters" | "büyük-hal" | "küçük-hal", 1) => &[(&[Text], Value(Text))],
        ("son", 1) => &[(&[Text], Optional(Character))],
        ("boşluk", 1) => &[(&[Text], Boolean)],
        ("öğe", 2) => &[(&[Text, Integer], Optional(Character))],
        ("alış" | "bırakış", 2) => &[(&[Text, Integer], Value(Text))],
        ("satırlar" | "kelimeler", 1) => &[(&[Text], List(Text))],
        ("tam-sayı-hal", 1) => &[(&[Text], Optional(Integer)), (&[Character], Value(Integer))],
        ("ondalık-sayı-hal", 1) => &[(&[Text], Optional(Float)), (&[Integer], Value(Float))],
        ("karakter-hal", 1) => &[(&[Integer], Optional(Character))],
        ("dizge-hal", 1) => &[
            (&[Integer], Value(Text)),
            (&[Float], Value(Text)),
            (&[Character], Value(Text)),
        ],
        ("büyük" | "küçük", 1) => &[(&[Character], Value(Character))],
        (
            "harflik" | "rakamlık" | "harf-rakamlık" | "büyük-harflik" | "küçük-harflik"
            | "boşlukluk",
            1,
        ) => &[(&[Character], Boolean)],
        ("boş-küme", 0) => &[(&[], Value(Set))],
        ("boş-sözlük", 0) => &[(&[], Value(Dictionary))],
        ("boyut", 1) => &[(&[Set], Value(Integer)), (&[Dictionary], Value(Integer))],
        ("ek", 2) => &[(&[Set, Datum], Value(Set))],
        ("ek", 3) => &[(&[Dictionary, Datum, Datum], Value(Dictionary))],
        ("çıkarılmış", 2) => &[
            (&[Set, Datum], Value(Set)),
            (&[Dictionary, Datum], Value(Dictionary)),
        ],
        ("üyelik", 2) => &[(&[Set, Datum], Boolean)],
        ("karşılık", 2) => &[(&[Dictionary, Datum], Optional(Datum))],
        ("liste-hal", 1) => &[(&[Set], List(Datum)), (&[Dictionary], ListOfPairs)],
        _ => &[],
    }
}
