//! Lower primitive calls to typed Rust operations.
use crate::ast::{Identifier, Parameter, PrimitiveType, TypeKind};
use crate::typecheck::Term;

use super::{Result, unsupported};

pub(super) fn primitive(
    name: &Identifier,
    args: &[String],
    parameters: &[Parameter],
    _result: &Term,
    start: impl std::fmt::Display,
) -> Result<String> {
    use PrimitiveType::{Character, Float, Integer, String};

    let scalar = |index: usize| match parameters.get(index).map(|parameter| &parameter.ty.kind) {
        Some(TypeKind::Primitive(ty)) => Some(*ty),
        _ => None,
    };
    let named = |index: usize, spelling: &str| {
        let kind = parameters.get(index).map(|parameter| &parameter.ty.kind);
        let kind = match kind {
            Some(TypeKind::Application(head, _)) => Some(&head.kind),
            other => other,
        };
        matches!(kind, Some(TypeKind::Named(name)) if name.qualifiers.is_empty() && name.name.as_ref() == spelling)
    };

    let (first, second) = (scalar(0), scalar(1));
    let integers = (first, second) == (Some(Integer), Some(Integer));
    let floats = (first, second) == (Some(Float), Some(Float));
    let numbers = integers || floats;
    let strings = (first, second) == (Some(String), Some(String));
    let is_string = first == Some(String);
    let is_character = first == Some(Character);
    let is_integer = first == Some(Integer);
    let is_float = first == Some(Float);
    let is_set = named(0, "küme");
    let is_dictionary = named(0, "sözlük");
    let is_collection = is_set || is_dictionary;
    let source =
        "{ let path = std::path::Path::new(source_file); path.is_absolute().then_some(path) }";

    let spelling = name.to_string();
    let expression = match (spelling.as_str(), args) {
        ("yaz", [value]) if is_float => format!(
            "primitive_support::write_line(primitive_support::show_float({value})).unwrap_or_else(|error| fail_io({start}, error))"
        ),
        ("yaz", [value]) if first.is_some() => {
            format!(
                "primitive_support::write_line({value}).unwrap_or_else(|error| fail_io({start}, error))"
            )
        }
        ("yaz", [path, text]) if strings => {
            format!("primitive_support::write_text({source}, &{path}, &{text})")
        }
        ("oku", []) => {
            format!(
                "primitive_support::read_line().unwrap_or_else(|error| fail_io({start}, error))"
            )
        }
        ("oku", [path]) if is_string => format!("primitive_support::read_text({source}, &{path})"),
        ("argüman-oku", []) => "primitive_support::arguments(std::path::Path::new(ENTRY))".into(),
        ("çevreden-oku", [key]) if is_string => {
            format!("primitive_support::read_environment(&{key})")
        }
        ("dur", []) => "()".into(),
        ("sayı-çek", [left, right]) if integers => format!(
            "primitive_support::random_inclusive(&{left}, &{right}).unwrap_or_else(|error| fail_random({start}, error))"
        ),
        ("toplam", [left, right]) if integers => format!("&{left} + &{right}"),
        ("fark", [left, right]) if integers => format!("&{left} - &{right}"),
        ("çarpım", [left, right]) if integers => format!("&{left} * &{right}"),
        ("bölüm", [left, right]) if integers => {
            format!("primitive_support::integer_div(&{left}, &{right})")
        }
        ("kalan", [left, right]) if integers => {
            format!("primitive_support::integer_mod(&{left}, &{right})")
        }
        ("toplam", [left, right]) if floats => format!("{left} + {right}"),
        ("fark", [left, right]) if floats => format!("{left} - {right}"),
        ("çarpım", [left, right]) if floats => format!("{left} * {right}"),
        ("bölüm", [left, right]) if floats => {
            format!("primitive_support::float_div({left}, {right})")
        }
        ("kalan", [left, right]) if floats => {
            format!("primitive_support::float_mod({left}, {right})")
        }
        ("eşitlik", [left, right]) if first.is_some() && first == second => {
            format!("{left} == {right}")
        }
        ("eşitlik", [_, _]) if first.is_some() && second.is_some() => "false".into(),
        ("küçüklük", [left, right]) if numbers => format!("{left} < {right}"),
        ("küçük-eşitlik", [left, right]) if numbers => format!("{left} <= {right}"),
        ("büyüklük", [left, right]) if numbers => format!("{left} > {right}"),
        ("büyük-eşitlik", [left, right]) if numbers => format!("{left} >= {right}"),
        ("karekök", [value]) if is_float => format!("{value}.sqrt()"),
        ("taban", [value]) if is_float => {
            format!("Integer::from_f64({value}.floor()).unwrap_or_default()")
        }
        ("tavan", [value]) if is_float => {
            format!("Integer::from_f64({value}.ceil()).unwrap_or_default()")
        }
        ("uzunluk", [text]) if is_string => format!("Integer::from({text}.chars().count())"),
        ("birleşim", [left, right]) if strings => {
            format!("std::rc::Rc::<str>::from([{left}.as_ref(), {right}.as_ref()].concat())")
        }
        ("ters", [text]) if is_string => {
            format!(
                "std::rc::Rc::<str>::from({text}.chars().rev().collect::<std::string::String>())"
            )
        }
        ("son", [text]) if is_string => format!("{text}.chars().next_back()"),
        ("boşluk", [text]) if is_string => format!("{text}.is_empty()"),
        ("öğe", [text, count]) if is_string && second == Some(Integer) => {
            format!("primitive_support::char_at(&{text}, &{count})")
        }
        ("alış", [text, count]) if is_string && second == Some(Integer) => {
            format!("primitive_support::take_chars(&{text}, &{count})")
        }
        ("bırakış", [text, count]) if is_string && second == Some(Integer) => {
            format!("primitive_support::drop_chars(&{text}, &{count})")
        }
        ("satırlar", [text]) if is_string => format!(
            "crate::support::List::from_vec({text}.split_terminator('\\n').map(std::rc::Rc::<str>::from).collect())"
        ),
        ("kelimeler", [text]) if is_string => format!(
            "crate::support::List::from_vec({text}.split_whitespace().map(std::rc::Rc::<str>::from).collect())"
        ),
        ("büyük-hal", [text]) if is_string => {
            format!("std::rc::Rc::<str>::from({text}.to_uppercase())")
        }
        ("küçük-hal", [text]) if is_string => {
            format!("std::rc::Rc::<str>::from({text}.to_lowercase())")
        }
        ("tam-sayı-hal", [text]) if is_string => format!("Integer::parse({text}.trim())"),
        ("tam-sayı-hal", [value]) if is_character => format!("Integer::from(u32::from({value}))"),
        ("ondalık-sayı-hal", [text]) if is_string => format!("{text}.trim().parse::<f64>().ok()"),
        ("ondalık-sayı-hal", [value]) if is_integer => {
            format!("primitive_support::integer_to_float(&{value})")
        }
        ("karakter-hal", [value]) if is_integer => {
            format!("{value}.to_u32().and_then(char::from_u32)")
        }
        ("dizge-hal", [value]) if is_integer || is_character => {
            format!("std::rc::Rc::<str>::from({value}.to_string())")
        }
        ("dizge-hal", [value]) if is_float => {
            format!("std::rc::Rc::<str>::from(primitive_support::show_float({value}))")
        }
        ("büyük", [value]) if is_character => {
            format!("{value}.to_uppercase().next().unwrap_or({value})")
        }
        ("küçük", [value]) if is_character => {
            format!("{value}.to_lowercase().next().unwrap_or({value})")
        }
        ("harflik", [value]) if is_character => {
            format!("primitive_support::is_letter({value}, LETTER_RANGES)")
        }
        ("rakamlık", [value]) if is_character => format!("{value}.is_ascii_digit()"),
        ("harf-rakamlık", [value]) if is_character => {
            format!("primitive_support::is_letter({value}, LETTER_RANGES) || {value}.is_numeric()")
        }
        ("büyük-harflik", [value]) if is_character => format!("{value}.is_uppercase()"),
        ("küçük-harflik", [value]) if is_character => format!("{value}.is_lowercase()"),
        ("boşlukluk", [value]) if is_character => format!("{value}.is_whitespace()"),
        ("boş-küme", []) => "primitive_support::Set::new()".into(),
        ("boş-sözlük", []) => "primitive_support::Dictionary::new()".into(),
        ("boyut", [collection]) if is_collection => format!("Integer::from({collection}.len())"),
        ("ek", [set, item]) if is_set => format!("{set}.insert({item})"),
        ("ek", [dictionary, key, value]) if is_dictionary => {
            format!("{dictionary}.insert({key}, {value})")
        }
        ("çıkarılmış", [collection, item]) if is_collection => {
            format!("{collection}.remove(&{item})")
        }
        ("üyelik", [set, item]) if is_set => format!("{set}.contains(&{item})"),
        ("karşılık", [dictionary, key]) if is_dictionary => {
            format!("{dictionary}.get(&{key}).cloned()")
        }
        ("birleşim", [left, right])
            if (is_set && named(1, "küme")) || (is_dictionary && named(1, "sözlük")) =>
        {
            format!("{left}.union(&{right})")
        }
        ("liste-hal", [collection]) if is_collection => format!("{collection}.to_list()"),
        _ if !parameters.is_empty()
            && parameters
                .iter()
                .all(|parameter| matches!(parameter.ty.kind, TypeKind::Primitive(_))) =>
        {
            format!("fail_invalid_primitive({start}, {spelling:?})")
        }
        _ => {
            return Err(unsupported(format!(
                "primitive {name} with these parameter types"
            )));
        }
    };
    Ok(expression)
}
