//! Lower primitive calls to typed Rust operations.

use super::{Input, Result, unsupported};

pub(super) fn render(spelling: &str, args: &[String], shapes: &[Input]) -> Result<String> {
    use Input::{Character, Dictionary, Float, Integer, Set, Text};

    let (first, second) = (shapes.first().copied(), shapes.get(1).copied());
    let integers = (first, second) == (Some(Integer), Some(Integer));
    let floats = (first, second) == (Some(Float), Some(Float));
    let numbers = integers || floats;
    let strings = (first, second) == (Some(Text), Some(Text));
    let is_string = first == Some(Text);
    let is_character = first == Some(Character);
    let is_integer = first == Some(Integer);
    let is_float = first == Some(Float);
    let is_set = first == Some(Set);
    let is_dictionary = first == Some(Dictionary);
    let is_collection = is_set || is_dictionary;
    let source =
        "{ let path = std::path::Path::new(source_file); path.is_absolute().then_some(path) }";

    let expression = match (spelling, args) {
        ("yaz", [value]) if is_float => format!(
            "primitive_support::write_line(primitive_support::show_float({value})).unwrap_or_else(|error| fail_io(site, error))"
        ),
        ("yaz", [value]) if first.is_some_and(Input::is_scalar) => {
            format!(
                "primitive_support::write_line({value}).unwrap_or_else(|error| fail_io(site, error))"
            )
        }
        ("yaz", [path, text]) if strings => {
            format!("primitive_support::write_text({source}, &{path}, &{text})")
        }
        ("oku", []) => {
            "primitive_support::read_line().unwrap_or_else(|error| fail_io(site, error))".into()
        }
        ("oku", [path]) if is_string => format!("primitive_support::read_text({source}, &{path})"),
        ("argüman-oku", []) => "primitive_support::arguments(std::path::Path::new(ENTRY))".into(),
        ("çevreden-oku", [key]) if is_string => {
            format!("primitive_support::read_environment(&{key})")
        }
        ("dur", []) => "()".into(),
        ("sayı-çek", [left, right]) if integers => format!(
            "primitive_support::random_inclusive(&{left}, &{right}).unwrap_or_else(|error| fail_random(site, error))"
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
        ("eşitlik", [left, right]) if first.is_some_and(Input::is_scalar) && first == second => {
            format!("{left} == {right}")
        }
        ("eşitlik", [_, _])
            if first.is_some_and(Input::is_scalar) && second.is_some_and(Input::is_scalar) =>
        {
            "false".into()
        }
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
            "{text}.split_terminator('\\n').map(std::rc::Rc::<str>::from).collect::<Vec<_>>()"
        ),
        ("kelimeler", [text]) if is_string => {
            format!("{text}.split_whitespace().map(std::rc::Rc::<str>::from).collect::<Vec<_>>()")
        }
        ("büyük-hal", [text]) if is_string => {
            format!("std::rc::Rc::<str>::from(primitive_support::uppercase(&{text}))")
        }
        ("küçük-hal", [text]) if is_string => {
            format!("std::rc::Rc::<str>::from(primitive_support::lowercase(&{text}))")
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
            format!(
                "primitive_support::uppercase(&{value}.to_string()).chars().next().unwrap_or({value})"
            )
        }
        ("küçük", [value]) if is_character => {
            format!(
                "primitive_support::lowercase(&{value}.to_string()).chars().next().unwrap_or({value})"
            )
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
        ("birleşim", [left, right]) if is_collection && first == second => {
            format!("{left}.union(&{right})")
        }
        ("liste-hal", [collection]) if is_collection => format!("{collection}.to_list()"),
        _ if !shapes.is_empty() && shapes.iter().all(|shape| shape.is_scalar()) => {
            format!("fail_invalid_primitive(site, {spelling:?})")
        }
        _ => {
            return Err(unsupported(format!(
                "primitive {spelling} with these parameter types"
            )));
        }
    };
    Ok(expression)
}
