use crate::{Format, Key, KeyKind, KeyName, Kind, RawValue, ValueName, error, etc, wine};

use std::sync::atomic::{AtomicBool, Ordering};

use nom::{
    AsChar, IResult,
    branch::alt,
    bytes::complete::{escaped_transform, tag, take_till, take_till1, take_while, take_while_m_n},
    character::complete::{char, hex_digit1, line_ending, none_of, space0},
    combinator::{eof, opt, value},
    multi::{fold_many0, many1, separated_list0},
    sequence::{delimited, terminated, tuple},
};

fn flush_surrogate(out: &mut String, pending_high: &mut Option<u16>) {
    if pending_high.take().is_some() {
        out.push(char::REPLACEMENT_CHARACTER);
    }
}

fn push_utf16_unit(out: &mut String, pending_high: &mut Option<u16>, unit: u16) {
    match unit {
        0xD800..=0xDBFF => {
            flush_surrogate(out, pending_high);
            *pending_high = Some(unit);
        }
        0xDC00..=0xDFFF => {
            if let Some(high) = pending_high.take() {
                let combined = 0x10000 + (((high as u32 - 0xD800) << 10) | (unit as u32 - 0xDC00));
                out.push(char::from_u32(combined).unwrap_or(char::REPLACEMENT_CHARACTER));
            } else {
                out.push(char::REPLACEMENT_CHARACTER);
            }
        }
        _ => {
            flush_surrogate(out, pending_high);
            out.push(char::from_u32(unit as u32).unwrap_or(char::REPLACEMENT_CHARACTER));
        }
    }
}

fn unescape_wine(input: &str, terminator: char) -> IResult<&str, String> {
    let mut out = String::new();
    let mut pending_high: Option<u16> = None;
    let mut chars = input.char_indices().peekable();

    while let Some((idx, ch)) = chars.next() {
        if ch == terminator {
            flush_surrogate(&mut out, &mut pending_high);
            return Ok((&input[idx..], out));
        }

        if ch != '\\' {
            flush_surrogate(&mut out, &mut pending_high);
            out.push(ch);
            continue;
        }

        let Some((_, escaped)) = chars.next() else {
            return Err(nom::Err::Error(nom::error::Error::new(
                &input[idx..],
                nom::error::ErrorKind::EscapedTransform,
            )));
        };

        match escaped {
            'x' => {
                let mut code: u16 = 0;
                let mut digits = 0;
                while digits < 4 {
                    if let Some(&(_, hex_ch)) = chars.peek()
                        && let Some(val) = hex_ch.to_digit(16)
                    {
                        chars.next();
                        code = (code << 4) | (val as u16);
                        digits += 1;
                    } else {
                        break;
                    }
                }
                if digits == 0 {
                    return Err(nom::Err::Error(nom::error::Error::new(
                        &input[idx..],
                        nom::error::ErrorKind::HexDigit,
                    )));
                }
                push_utf16_unit(&mut out, &mut pending_high, code);
            }
            other => {
                flush_surrogate(&mut out, &mut pending_high);
                out.push(etc::wine_unescape_char(other).unwrap_or(other));
            }
        }
    }

    Err(nom::Err::Error(nom::error::Error::new(
        input,
        nom::error::ErrorKind::Tag,
    )))
}

pub fn registry(raw: &str) -> Result<(Format, Vec<Element>), error::Deserialize> {
    match elements(raw) {
        Ok((_, (format, elements))) => match format {
            RawFormat::Valid(format) => Ok((format, elements)),
            RawFormat::Invalid(format) => Err(error::Deserialize::UnknownFormat(format)),
        },
        Err(_) => Err(error::Deserialize::Unparsable),
    }
}

fn ws<'a, F, O, E: nom::error::ParseError<&'a str>>(inner: F) -> impl FnMut(&'a str) -> IResult<&'a str, O, E>
where
    F: 'a,
    F: Fn(&'a str) -> IResult<&'a str, O, E>,
{
    delimited(space0, inner, space0)
}

#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
pub enum RawFormat {
    Valid(Format),
    Invalid(String),
}

#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
pub enum Element {
    Key(KeyName, Key),
    Value(ValueName, RawValue),
    WineGlobalOption(wine::GlobalOption),
    WineKeyOption(wine::KeyOption),
    Comment,
    Blank,
}

pub fn elements(input: &str) -> IResult<&str, (RawFormat, Vec<Element>)> {
    let (input, format) = self::format(input)?;

    let RawFormat::Valid(valid_format) = format else {
        return Ok((input, (format, vec![])));
    };

    let found_key = AtomicBool::new(false);

    let (input, elements) = fold_many0(
        |x| element(x, valid_format, found_key.load(Ordering::Relaxed)),
        Vec::new,
        |mut acc, element| {
            match &element {
                Element::Key { .. } => {
                    found_key.store(true, Ordering::Relaxed);
                }
                Element::Blank => {
                    return acc;
                }
                _ => {}
            }

            acc.push(element);
            acc
        },
    )(input)?;

    Ok((input, (format, elements)))
}

pub fn element(input: &str, format: Format, found_key: bool) -> IResult<&str, Element> {
    let key = |x| {
        key(x, format).map(|(input, output)| match output {
            Some((x, y)) => (input, Element::Key(x, y)),
            None => (input, Element::Blank),
        })
    };
    let named_value = |x| {
        named_value(x, format).map(|(input, output)| match output {
            Some((x, y)) => (input, Element::Value(x, y)),
            None => (input, Element::Blank),
        })
    };
    let comment = |x| comment(x).map(|(input, _)| (input, Element::Comment));
    let blank = |x| blank(x).map(|(input, _)| (input, Element::Blank));
    let unrecognized = |x| unrecognized_line(x).map(|(input, _)| (input, Element::Blank));

    let (input, element) = if format.is_wine() {
        if found_key {
            let wine_key_option = |x| wine_key_option(x).map(|(input, output)| (input, Element::WineKeyOption(output)));
            alt((named_value, key, wine_key_option, comment, blank, unrecognized))(input)?
        } else {
            let wine_global_option =
                |x| wine_global_option(x).map(|(input, output)| (input, Element::WineGlobalOption(output)));
            alt((named_value, key, wine_global_option, comment, blank, unrecognized))(input)?
        }
    } else {
        alt((named_value, key, comment, blank, unrecognized))(input)?
    };

    Ok((input, element))
}

pub fn format(input: &str) -> IResult<&str, RawFormat> {
    let input = input.strip_prefix('\u{feff}').unwrap_or(input);
    let tail = || alt((tag(" "), tag("\t"), tag("\n"), tag("\r"), tag(";"), eof));

    for (raw_format, format) in [
        (Format::REGEDIT_4, Format::Regedit4),
        (Format::REGEDIT_5, Format::Regedit5),
        (Format::WINE_2, Format::Wine2),
    ] {
        let (input, header) = opt(terminated(tag(raw_format), tail()))(input)?;
        if header.is_some() {
            return Ok((input, RawFormat::Valid(format)));
        }
    }

    let (input, format) = take_till(|x| matches!(x, '\n' | '\r'))(input)?;
    Ok((input, RawFormat::Invalid(format.to_string())))
}

pub fn comment(input: &str) -> IResult<&str, &str> {
    let (input, _) = char(';')(input)?;
    let (input, comment) = take_while(|x| x != '\n' && x != '\r')(input)?;

    Ok((input, comment))
}

pub fn blank(input: &str) -> IResult<&str, &str> {
    let (input, blank) = take_till1(|x| matches!(x, '[' | '@' | '"' | '#' | ';'))(input)?;

    Ok((input, blank))
}

fn unrecognized_line(input: &str) -> IResult<&str, &str> {
    let (input, line) = take_till1(|x| matches!(x, '\n' | '\r'))(input)?;
    let (input, _) = opt(line_ending)(input)?;

    Ok((input, line))
}

pub fn key(input: &str, format: Format) -> IResult<&str, Option<(KeyName, Key)>> {
    let (input, _) = char('[')(input)?;

    let (input, space) = opt(alt((char(' '), char(']'))))(input)?;
    if space.is_some() {
        return Ok((input, None));
    }

    let (input, deleted) = opt(char('-'))(input)?;

    let (input, space) = opt(alt((char(' '), char(']'))))(input)?;
    if space.is_some() {
        return Ok((input, None));
    }

    let (input_out, line) = take_till(|x| x == '\n' || x == '\r')(input)?;

    let (name, tail) = if format.is_wine() {
        let Ok((rest, name)) = unescape_wine(line, ']') else {
            return Ok((input_out, None));
        };
        (name, rest.strip_prefix(']').unwrap_or(rest))
    } else {
        match line.rfind("]") {
            Some(i) => (line[..i].to_string(), &line[i + 1..]),
            None => return Ok((input_out, None)),
        }
    };

    let addendum = tail.split(';').next().unwrap().trim().to_string();
    let addendum = (!addendum.is_empty()).then_some(addendum);

    let key = Key {
        kind: if deleted.is_some() {
            KeyKind::Delete
        } else {
            KeyKind::Add
        },
        addendum,
        ..Default::default()
    };

    Ok((input_out, Some((KeyName::new(name), key))))
}

pub fn named_value(input: &str, format: Format) -> IResult<&str, Option<(ValueName, RawValue)>> {
    let (input, _) = space0(input)?;
    let (input, name) = value_name(input, format)?;
    let (input, _) = ws(char('='))(input)?;
    let (input, value) = value_data(input, format)?;
    let (input, _) = space0(input)?;

    // Regedit won't import the value if there's garbage at the end of the line.
    let (input, _) = opt(comment)(input)?;
    let (input, eol) = opt(line_ending)(input)?;
    let (input, eof) = opt(eof)(input)?;
    if eol.is_none() && eof.is_none() {
        return Ok((input, None));
    }

    Ok((input, Some((name, value))))
}

pub fn value_name(input: &str, format: Format) -> IResult<&str, ValueName> {
    let (input, _) = space0(input)?;
    if format.is_wine() {
        alt((default_value_name, specific_value_name_wine))(input)
    } else {
        alt((default_value_name, specific_value_name))(input)
    }
}

fn default_value_name(input: &str) -> IResult<&str, ValueName> {
    let (input, _) = char('@')(input)?;

    Ok((input, ValueName::Default))
}

fn specific_value_name(input: &str) -> IResult<&str, ValueName> {
    let (input, read) = delimited(
        char('"'),
        opt(escaped_transform(
            none_of("\\\""),
            '\\',
            alt((value("\\", tag("\\")), value("\"", tag("\"")))),
        )),
        char('"'),
    )(input)?;

    let name = read.unwrap_or_default();
    if name.is_empty() {
        Ok((input, ValueName::Default))
    } else {
        Ok((input, ValueName::Named(name)))
    }
}

fn specific_value_name_wine(input: &str) -> IResult<&str, ValueName> {
    let (input, read) = delimited(char('"'), |i| unescape_wine(i, '"'), char('"'))(input)?;

    if read.is_empty() {
        Ok((input, ValueName::Default))
    } else {
        Ok((input, ValueName::Named(read)))
    }
}

pub fn value_data(input: &str, format: Format) -> IResult<&str, RawValue> {
    if format.is_wine() {
        alt((value_delete, value_dword, value_sz_wine, value_hex, value_str))(input)
    } else {
        alt((value_delete, value_dword, value_sz, value_hex))(input)
    }
}

fn value_delete(input: &str) -> IResult<&str, RawValue> {
    let (input, _) = char('-')(input)?;

    Ok((input, RawValue::Delete))
}

fn value_dword(input: &str) -> IResult<&str, RawValue> {
    let (input, _) = tag("dword:")(input)?;
    let (input, _) = space0(input)?;

    let (input, read) = take_while_m_n(1, 8, |x: char| x.is_ascii_hexdigit())(input)?;

    let Ok(value) = u32::from_str_radix(read, 16) else {
        return Err(nom::Err::Error(nom::error::Error::new(
            input,
            nom::error::ErrorKind::HexDigit,
        )));
    };

    Ok((input, RawValue::Dword(value)))
}

fn value_sz(input: &str) -> IResult<&str, RawValue> {
    let (input, read) = delimited(
        char('"'),
        opt(escaped_transform(
            none_of("\\\""),
            '\\',
            alt((value("\\", tag("\\")), value("\"", tag("\"")))),
        )),
        char('"'),
    )(input)?;

    Ok((input, RawValue::Sz(read.unwrap_or_default())))
}

fn value_sz_wine(input: &str) -> IResult<&str, RawValue> {
    let (input, read) = delimited(char('"'), |i| unescape_wine(i, '"'), char('"'))(input)?;

    Ok((input, RawValue::Sz(read)))
}

fn hex_line_continuation(input: &str) -> IResult<&str, ()> {
    let (input, _) = tuple((
        char('\\'),
        take_while(|x| !matches!(x, '\n' | '\r')),
        many1(line_ending),
        space0,
    ))(input)?;
    Ok((input, ()))
}

fn value_hex(input: &str) -> IResult<&str, RawValue> {
    let (input, _) = tag("hex")(input)?;

    let (input, kind) = opt(delimited(char('('), hex_digit1, char(')')))(input)?;
    let kind = kind
        .and_then(|kind| u8::from_str_radix(kind, 16).ok())
        .map(Kind::from)
        .unwrap_or(Kind::Binary);

    let (input, _) = char(':')(input)?;
    let (input, _) = space0(input)?;
    let (input, _) = opt(hex_line_continuation)(input)?;

    let (input, bytes) = separated_list0(
        tuple((space0, char(','), space0, opt(hex_line_continuation))),
        take_while_m_n(2, 2, |x: char| x.is_ascii_hexdigit()),
    )(input)?;

    let bytes = bytes
        .into_iter()
        .filter_map(|x| u8::from_str_radix(x, 16).ok())
        .collect();

    Ok((input, RawValue::Hex { kind, bytes }))
}

fn value_str(input: &str) -> IResult<&str, RawValue> {
    let (input, _) = tag("str")(input)?;

    let (input, kind) = opt(delimited(char('('), hex_digit1, char(')')))(input)?;
    let kind = kind
        .and_then(|kind| u8::from_str_radix(kind, 16).ok())
        .map(Kind::from)
        .unwrap_or(Kind::Sz);

    let (input, _) = char(':')(input)?;
    let (input, _) = space0(input)?;

    let (input, data) = delimited(char('"'), |i| unescape_wine(i, '"'), char('"'))(input)?;

    Ok((input, RawValue::Str { kind, data }))
}

pub fn wine_global_option(input: &str) -> IResult<&str, wine::GlobalOption> {
    let (input, _) = char('#')(input)?;
    let (input, line) = take_while(|x| !matches!(x, '\n' | '\r'))(input)?;

    if let Some(arch) = line.strip_prefix("arch=")
        && !arch.is_empty()
    {
        return Ok((input, wine::GlobalOption::Arch(arch.to_string())));
    }

    Ok((input, wine::GlobalOption::Other(line.to_string())))
}

pub fn wine_key_option(input: &str) -> IResult<&str, wine::KeyOption> {
    let (input, _) = char('#')(input)?;
    let (input, line) = take_while(|x| !matches!(x, '\n' | '\r'))(input)?;

    if let Some(rest) = line.strip_prefix("class=\"")
        && let Ok((tail, class)) = unescape_wine(rest, '"')
        && tail == "\""
    {
        return Ok((input, wine::KeyOption::Class(class)));
    }

    if let Some(time) = line.strip_prefix("time=")
        && !time.is_empty()
        && time.chars().all(AsChar::is_hex_digit)
    {
        return Ok((input, wine::KeyOption::Time(time.to_string())));
    }

    if line == "link" {
        return Ok((input, wine::KeyOption::Link));
    }

    Ok((input, wine::KeyOption::Other(line.to_string())))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::Kind;
    use pretty_assertions::assert_eq;
    use test_case::test_case;

    #[test_case("Windows Registry Editor Version 5.00; blah", Format::Regedit5 ; "comment after format")]
    #[test_case("\u{feff}Windows Registry Editor Version 5.00\n", Format::Regedit5 ; "leading bom")]
    #[test_case("Windows Registry Editor Version 5.00", Format::Regedit5 ; "regedit5 eof")]
    #[test_case("REGEDIT4", Format::Regedit4 ; "regedit4 eof")]
    #[test_case("WINE REGISTRY Version 2", Format::Wine2 ; "wine2 eof")]
    fn format_normalization(input: &str, output: Format) {
        assert_eq!(output, registry(input).unwrap().0)
    }

    #[test_case("foo" ; "unknown")]
    #[test_case("REGEDIT40" ; "prefix without delimiter")]
    fn invalid_format(input: &str) {
        match registry(input).unwrap_err() {
            error::Deserialize::UnknownFormat(format) if format == input => {}
            _ => panic!(),
        }
    }

    #[test_case("[HKEY_CURRENT_USER] ; blah", vec![
        Element::Key(KeyName::new("HKEY_CURRENT_USER"), Key::new()),
    ] ; "comment after key")]
    #[test_case("; blah", vec![Element::Comment] ; "whole line comment")]
    #[test_case(r#""a;b"="x;y";foo"#, vec![
        Element::Value(ValueName::named("a;b"), RawValue::Sz("x;y".to_string())),
    ] ; "quoted semicolons")]
    #[test_case(r#""a;b\"c"="x\"y;z";foo"#, vec![
        Element::Value(ValueName::named("a;b\"c"), RawValue::Sz("x\"y;z".to_string())),
    ] ; "quoted semicolons plus escaped quotes")]
    #[test_case("\"foo\"=hex:00,\\\n  01,\\\n  02", vec![
        Element::Value(ValueName::named("foo"), RawValue::Hex { kind: Kind::Binary, bytes: vec![0, 1, 2] }),
    ] ; "concatenated lines")]
    #[test_case("\"foo\"=hex:\\\n  01,02", vec![
        Element::Value(ValueName::named("foo"), RawValue::Hex { kind: Kind::Binary, bytes: vec![1, 2] }),
    ] ; "concatenated line immediately after hex colon")]
    #[test_case("\"very_long_name\"=hex(3):\\ ; blah\n  01,\\\n  02", vec![
        Element::Value(ValueName::named("very_long_name"), RawValue::Hex { kind: Kind::Binary, bytes: vec![1, 2] }),
    ] ; "concatenated line immediately after typed hex colon with comment")]
    #[test_case("\"foo\"=hex:\\\n01,02", vec![
        Element::Value(ValueName::named("foo"), RawValue::Hex { kind: Kind::Binary, bytes: vec![1, 2] }),
    ] ; "concatenated line without indentation")]
    #[test_case("\"foo\"=hex:00,\\ ; blah\n  01; blah", vec![
        Element::Value(ValueName::named("foo"), RawValue::Hex { kind: Kind::Binary, bytes: vec![0, 1] }),
    ] ; "concatenated line with comment")]
    #[test_case("\"x\"=dword:00000000\n\"y\"=dword:00000001\\\n\"z\"=dword:00000002", vec![
        Element::Value(ValueName::named("x"), RawValue::Dword(0)),
        Element::Value(ValueName::named("z"), RawValue::Dword(2)),
    ] ; "garbage after value data")]
    #[test_case("[foo;bar]", vec![
        Element::Key(KeyName::new("foo;bar"), Key::new()),
    ] ; "semicolon in key name")]
    #[test_case("[foo]bar]", vec![
        Element::Key(KeyName::new("foo]bar"), Key::new()),
    ] ; "bracket in key name")]
    #[test_case("[foo]bar;];", vec![
        Element::Key(KeyName::new("foo]bar;"), Key::new()),
    ] ; "semicolon and bracket in key name")]
    #[test_case("[foo\"bar]\n\"baz;\"=hex:00", vec![
        Element::Key(KeyName::new("foo\"bar"), Key::new()),
        Element::Value(ValueName::named("baz;"), RawValue::Hex { kind: Kind::Binary, bytes: vec![0] }),
    ] ; "quote in key name")]
    #[test_case("#hash-line\n[foo]\n\"a\"=\"1\"", vec![
        Element::Key(KeyName::new("foo"), Key::new()),
        Element::Value(ValueName::named("a"), RawValue::Sz("1".to_string())),
    ] ; "hash line in non-wine format")]
    #[test_case("\"x\"=dword:00000000\n\"bad\"=unknown:1\n@=unknown:2\n\"bad\"\"=dword:00000001\n\"z\"=dword:00000002", vec![
        Element::Value(ValueName::named("x"), RawValue::Dword(0)),
        Element::Value(ValueName::named("z"), RawValue::Dword(2)),
    ] ; "unparsable value lines do not truncate file")]
    #[test_case("\"x\"=dword:00000000\n\"bad\"=unknown:1", vec![
        Element::Value(ValueName::named("x"), RawValue::Dword(0)),
    ] ; "unparsable value line at eof")]
    fn element_normalization(input: &str, output: Vec<Element>) {
        assert_eq!(
            output,
            registry(&format!("Windows Registry Editor Version 5.00\n{input}"))
                .unwrap()
                .1
        )
    }

    #[test_case("[foo]", "foo", Key::new() ; "simple")]
    #[test_case("[foo ]", "foo ", Key::new() ; "inner trailing space")]
    #[test_case("[[baz]]", "[baz]", Key::new() ; "extra brackets")]
    #[test_case("[foo] ; bar", "foo", Key::new() ; "comment")]
    #[test_case("[foo] bar", "foo", Key::new().with_addendum("bar".to_string()) ; "addendum")]
    #[test_case("[foo] bar ; baz", "foo", Key::new().with_addendum("bar".to_string()) ; "addendum with comment")]
    #[test_case(r"[foo\bar]", r"foo\bar", Key::new() ; "one backslash")]
    #[test_case(r"[foo\\bar]", r"foo\bar", Key::new() ; "multiple backslashes")]
    fn valid_keys(raw: &str, name: &str, parsed: Key) {
        assert_eq!(
            Some((KeyName(name.to_string()), parsed)),
            key(raw, Format::Regedit5).unwrap().1
        );
    }

    #[test_case("[]" ; "blank add key")]
    #[test_case("[-]" ; "blank delete key")]
    #[test_case("[ foo]" ; "inner leading space")]
    #[test_case("[foo" ; "no closing bracket")]
    fn invalid_keys(raw: &str) {
        assert_eq!(None, key(raw, Format::Regedit5).unwrap().1);
    }

    #[test_case(r#"foo\bar"#, r#"[foo\\bar]"# ; "regular backslash")]
    #[test_case(r#"foo"bar"#, r#"[foo"bar]"# ; "quote")]
    #[test_case("foo\0bar", "[foo\0bar]" ; "null")]
    #[test_case("fooあbar", "[fooあbar]" ; "Unicode")]
    fn escaped_keys_regedit5(unescaped: &str, raw: &str) {
        assert_eq!(unescaped, key(raw, Format::Regedit5).unwrap().1.unwrap().0.0.as_str());
    }

    #[test_case(r#"foo\bar"#, r#"[foo\\bar]"# ; "regular backslash")]
    #[test_case(r#"foo"bar"#, r#"[foo"bar]"# ; "quote")]
    #[test_case(r#"fo[o]bar"#, r#"[fo\[o\]bar]"# ; "bracket")]
    #[test_case(r#"foo]"#, r#"[foo\]]"# ; "trailing escaped bracket")]
    #[test_case("foo", "[foo] ; [comment]" ; "bracket in trailing comment")]
    #[test_case("foo", "[foo] 12345 ; [comment]" ; "addendum and bracket in trailing comment")]
    #[test_case("foo\tbar", r"[foo\tbar]" ; "tab")]
    #[test_case("caféabc", r"[caf\x00e9abc]" ; "zero-padded Unicode")]
    #[test_case("caféxyz", r"[caf\xe9xyz]" ; "short hex escape")]
    #[test_case(r"Software\x1234", r"[Software\\x1234]" ; "literal backslash x")]
    #[test_case("fooあbar", r"[foo\x3042bar]" ; "Unicode")]
    #[test_case(r"Control Panel\International\🌎🌏🌍", r"[Control Panel\\International\\\xd83c\xdf0e\xd83c\xdf0f\xd83c\xdf0d]" ; "surrogate pair")]
    fn escaped_keys_wine(unescaped: &str, raw: &str) {
        assert_eq!(unescaped, key(raw, Format::Wine2).unwrap().1.unwrap().0.0.as_str());
    }

    #[test]
    fn wine_key_with_bracket_in_comment_and_unclosed_bracket() {
        assert_eq!(
            Some((KeyName::new("foo"), Key::new().with_addendum("12345".to_string()))),
            key("[foo] 12345 ; [comment]", Format::Wine2).unwrap().1
        );
        assert_eq!(None, key(r"[foo\]", Format::Wine2).unwrap().1);
    }

    #[test_case("@=\"a\"", ValueName::Default, RawValue::Sz("a".to_string()) ; "simple")]
    #[test_case("  @ = \"b\" ", ValueName::Default, RawValue::Sz("b".to_string()) ; "whitespace")]
    #[test_case("\"eq=s\"=\"EQ=S\"", ValueName::Named("eq=s".to_string()), RawValue::Sz("EQ=S".to_string()) ; "quoted equal signs")]
    fn valid_named_values(raw: &str, name: ValueName, parsed: RawValue) {
        assert_eq!(Some((name, parsed)), named_value(raw, Format::Regedit5).unwrap().1);
    }

    #[test_case("@=\"foo\"\"", Format::Regedit5 ; "sz with unmatched quote")]
    #[test_case("@=str:\"foo\"\"", Format::Wine2 ; "str with unmatched quote")]
    #[test_case("@=dword:000000001", Format::Regedit5 ; "dword with more than 8 hex digits")]
    fn invalid_named_values_none(raw: &str, format: Format) {
        assert_eq!(None, named_value(raw, format).unwrap().1);
    }

    #[test_case("\"foo\"\"=dword:00000001" ; "name with unmatched quote")]
    fn invalid_named_values_err(raw: &str) {
        assert!(named_value(raw, Format::Regedit5).is_err());
    }

    #[test_case("@", ValueName::Default ; "default")]
    #[test_case("  @ ", ValueName::Default ; "default whitespace")]
    #[test_case("\"\"", ValueName::Default ; "empty quoted default")]
    #[test_case("\"foo\"", ValueName::Named("foo".to_string()) ; "sz simple")]
    #[test_case("\"eq=s\"", ValueName::Named("eq=s".to_string()) ; "sz inner equal signs")]
    #[test_case(r#""sp\\ec\"ial""#, ValueName::Named(r#"sp\ec"ial"#.to_string()) ; "sz escaped characters")]
    fn valid_value_names(raw: &str, parsed: ValueName) {
        assert_eq!(parsed, value_name(raw, Format::Regedit5).unwrap().1);
        assert_eq!(parsed, value_name(raw, Format::Wine2).unwrap().1);
    }

    #[test_case("\"\"", RawValue::Sz("".to_string()) ; "sz empty")]
    #[test_case("\"foo\"", RawValue::Sz("foo".to_string()) ; "sz simple")]
    #[test_case(r#""sp\\ec\"ial""#, RawValue::Sz(r#"sp\ec"ial"#.to_string()) ; "sz escaped characters")]
    #[test_case("dword:0", RawValue::Dword(0) ; "dword 0 unpadded")]
    #[test_case("dword:ff", RawValue::Dword(255) ; "dword 255 unpadded")]
    #[test_case("dword:00000000", RawValue::Dword(0) ; "dword 0")]
    #[test_case("dword:000000ff", RawValue::Dword(255) ; "dword 255")]
    #[test_case("dword:ffffffff", RawValue::Dword(u32::MAX) ; "dword max")]
    #[test_case("-", RawValue::Delete ; "delete")]
    #[test_case("hex:", RawValue::Hex { kind: Kind::Binary, bytes: vec![] } ; "hex empty")]
    #[test_case("hex:61", RawValue::Hex { kind: Kind::Binary, bytes: vec![0x61] } ; "hex a")]
    #[test_case("hex(2):00", RawValue::Hex { kind: Kind::ExpandSz, bytes: vec![0] } ; "hex expand-sz empty")]
    #[test_case("hex(7):00", RawValue::Hex { kind: Kind::MultiSz, bytes: vec![0] } ; "hex multi-sz empty")]
    #[test_case("hex(b):00,00,00,00,00,00,00,00", RawValue::Hex { kind: Kind::Qword, bytes: vec![0, 0, 0, 0, 0, 0, 0, 0] } ; "hex qword 0")]
    #[test_case("hex(b):01,00,00,00,00,00,00,00", RawValue::Hex { kind: Kind::Qword, bytes: vec![1, 0, 0, 0, 0, 0, 0, 0] } ; "hex qword 1")]
    #[test_case("hex(b):ff,00,00,00,00,00,00,00", RawValue::Hex { kind: Kind::Qword, bytes: vec![255, 0, 0, 0, 0, 0, 0, 0] } ; "hex qword 255")]
    fn valid_value_data(raw: &str, parsed: RawValue) {
        assert_eq!(parsed, value_data(raw, Format::Regedit5).unwrap().1);
    }

    #[test_case("str:\"foo\"", RawValue::Str { data: "foo".to_string(), kind: Kind::Sz } ; "str sz")]
    #[test_case("str(2):\"foo\"", RawValue::Str { data: "foo".to_string(), kind: Kind::ExpandSz } ; "str expand")]
    #[test_case("str(7):\"foo\"", RawValue::Str { data: "foo".to_string(), kind: Kind::MultiSz } ; "str multi")]
    fn valid_value_data_wine(raw: &str, parsed: RawValue) {
        assert_eq!(parsed, value_data(raw, Format::Wine2).unwrap().1);
    }

    #[test_case("str(0):\"foo\"" ; "str invalid")]
    fn invalid_value_data(raw: &str) {
        assert!(value_data(raw, Format::Regedit5).is_err());
    }

    #[test_case(r"", r#""""# ; "empty")]
    #[test_case(r#"foo\bar"#, r#""foo\\bar""# ; "regular backslash")]
    #[test_case(r#"foo"bar"#, r#""foo\"bar""# ; "quote")]
    fn escaped_value_data_regedit5(unescaped: &str, raw: &str) {
        assert_eq!(
            RawValue::Sz(unescaped.to_string()),
            value_data(raw, Format::Regedit5).unwrap().1
        );
    }

    #[test_case(r"", r#""""# ; "empty")]
    #[test_case(r#"foo\bar"#, r#""foo\\bar""# ; "regular backslash")]
    #[test_case(r#"foo"bar"#, r#""foo\"bar""# ; "quote")]
    #[test_case("foo\x07bar", r#""foo\abar""# ; "bell")]
    #[test_case("foo\x08bar", r#""foo\bbar""# ; "backspace")]
    #[test_case("foo\tbar", r#""foo\tbar""# ; "tab")]
    #[test_case("foo\nbar", r#""foo\nbar""# ; "new line")]
    #[test_case(r"foo\nx", r#""foo\\nx""# ; "backslash not new line")]
    #[test_case("foo\x0bbar", r#""foo\vbar""# ; "vertical tab")]
    #[test_case("foo\x0cbar", r#""foo\fbar""# ; "form feed")]
    #[test_case("foo\rbar", r#""foo\rbar""# ; "carriage return")]
    #[test_case(r"foo\rx", r#""foo\\rx""# ; "backslash not carriage return")]
    #[test_case("foo\x1bbar", r#""foo\ebar""# ; "escape")]
    #[test_case("foo\0bar", r#""foo\0bar""# ; "null")]
    #[test_case("foo\txyz", r#""foo\x9xyz""# ; "1-digit hex escape")]
    #[test_case("caféxyz", r#""caf\xe9xyz""# ; "2-digit hex escape")]
    #[test_case("caféxyz", r#""caf\x0e9xyz""# ; "3-digit hex escape")]
    #[test_case("caféabc", r#""caf\x00e9abc""# ; "4-digit hex escape")]
    #[test_case("ሴ5", r#""\x12345""# ; "4-digit max hex escape")]
    #[test_case("foo\x01\x1f\x7fbar", r#""foo\x0001\x001f\x007fbar""# ; "other control chars")]
    #[test_case("fooあbar", r#""foo\x3042bar""# ; "Unicode")]
    #[test_case("🌎", r#""\xd83c\xdf0e""# ; "surrogate pair")]
    #[test_case("\u{fffd}a", r#""\xd83ca""# ; "unpaired high surrogate")]
    #[test_case("\u{fffd}", r#""\xdf0e""# ; "unpaired low surrogate")]
    #[test_case(r"C:\x1234", r#""C:\\x1234""# ; "literal backslash x")]
    #[test_case(r"C:\ሴ", r#""C:\\\x1234""# ; "literal backslash followed by hex escape")]
    fn escaped_value_data_wine(unescaped: &str, raw: &str) {
        assert_eq!(
            RawValue::Sz(unescaped.to_string()),
            value_data(raw, Format::Wine2).unwrap().1
        );
    }

    #[test]
    fn escaped_wine_value_name_and_str_no_double_unescape() {
        assert_eq!(
            ValueName::Named(r"C:\x1234".to_string()),
            value_name(r#""C:\\x1234""#, Format::Wine2).unwrap().1
        );
        assert_eq!(
            ValueName::Named("foo\tbar".to_string()),
            value_name(r#""foo\tbar""#, Format::Wine2).unwrap().1
        );
        assert_eq!(
            RawValue::Str {
                kind: Kind::ExpandSz,
                data: r"C:\x1234\t".replace(r"\t", "\t"),
            },
            value_data(r#"str(2):"C:\\x1234\t""#, Format::Wine2).unwrap().1
        );
        assert!(value_data(r#""\xz""#, Format::Wine2).is_err());
    }

    #[test_case("#arch=win32", "", wine::GlobalOption::Arch("win32".to_string()) ; "arch")]
    #[test_case("#arch=win32\n[foo]", "\n[foo]", wine::GlobalOption::Arch("win32".to_string()) ; "arch multiline")]
    #[test_case("#arch=\n[foo]", "\n[foo]", wine::GlobalOption::Other("arch=".to_string()) ; "arch empty")]
    #[test_case("#foo", "", wine::GlobalOption::Other("foo".to_string()) ; "other")]
    #[test_case("#foo\n[bar]", "\n[bar]", wine::GlobalOption::Other("foo".to_string()) ; "other multiline lf")]
    #[test_case("#foo\r\n[bar]", "\r\n[bar]", wine::GlobalOption::Other("foo".to_string()) ; "other multiline crlf")]
    fn valid_wine_global_options(raw: &str, rest: &str, parsed: wine::GlobalOption) {
        assert_eq!((rest, parsed), wine_global_option(raw).unwrap());
    }

    #[test_case("#time=1f", "", wine::KeyOption::Time("1f".to_string()) ; "time")]
    #[test_case("#time=1f\n\"a\"=\"b\"", "\n\"a\"=\"b\"", wine::KeyOption::Time("1f".to_string()) ; "time multiline")]
    #[test_case("#time=\n\"a\"=\"b\"", "\n\"a\"=\"b\"", wine::KeyOption::Other("time=".to_string()) ; "time empty")]
    #[test_case("#time=xyz\n\"a\"=\"b\"", "\n\"a\"=\"b\"", wine::KeyOption::Other("time=xyz".to_string()) ; "time non-hex")]
    #[test_case("#class=\"foo\"", "", wine::KeyOption::Class("foo".to_string()) ; "class")]
    #[test_case(r#"#class="a\"b\\c\t\x00e9""#, "", wine::KeyOption::Class("a\"b\\c\té".to_string()) ; "class escaped")]
    #[test_case("#class=\"\"", "", wine::KeyOption::Class("".to_string()) ; "class empty")]
    #[test_case("#class=\"\"\n\"a\"=\"b\"", "\n\"a\"=\"b\"", wine::KeyOption::Class("".to_string()) ; "class empty multiline")]
    #[test_case("#class=\"unterminated\n\"a\"=\"b\"", "\n\"a\"=\"b\"", wine::KeyOption::Other("class=\"unterminated".to_string()) ; "class unterminated")]
    #[test_case("#class=\"foo\\\"\n\"a\"=\"b\"", "\n\"a\"=\"b\"", wine::KeyOption::Other("class=\"foo\\\"".to_string()) ; "class escaped quote without closing")]
    #[test_case("#link", "", wine::KeyOption::Link ; "link")]
    #[test_case("#link\n\"a\"=\"b\"", "\n\"a\"=\"b\"", wine::KeyOption::Link ; "link multiline")]
    #[test_case("#linker\n\"a\"=\"b\"", "\n\"a\"=\"b\"", wine::KeyOption::Other("linker".to_string()) ; "link prefix other")]
    #[test_case("#foo", "", wine::KeyOption::Other("foo".to_string()) ; "other")]
    #[test_case("#foo\n\"a\"=\"b\"", "\n\"a\"=\"b\"", wine::KeyOption::Other("foo".to_string()) ; "other multiline")]
    fn valid_wine_key_options(raw: &str, rest: &str, parsed: wine::KeyOption) {
        assert_eq!((rest, parsed), wine_key_option(raw).unwrap());
    }

    #[test]
    fn wine_options_do_not_swallow_following_lines() {
        let input = "\
WINE REGISTRY Version 2
#unknown=global

[Key1]
#class=\"\"
#unknown=key
\"a\"=\"1\"

[Key2]
\"b\"=\"2\"
";
        let (format, elements) = registry(input).unwrap();
        assert_eq!(Format::Wine2, format);
        assert_eq!(
            vec![
                Element::WineGlobalOption(wine::GlobalOption::Other("unknown=global".to_string())),
                Element::Key(KeyName::new("Key1"), Key::new()),
                Element::WineKeyOption(wine::KeyOption::Class("".to_string())),
                Element::WineKeyOption(wine::KeyOption::Other("unknown=key".to_string())),
                Element::Value(ValueName::named("a"), RawValue::Sz("1".to_string())),
                Element::Key(KeyName::new("Key2"), Key::new()),
                Element::Value(ValueName::named("b"), RawValue::Sz("2".to_string())),
            ],
            elements
        );
    }
}
