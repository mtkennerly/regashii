use std::path::Path;

use utf16string::{LittleEndian, WString};

use crate::{Format, error};

const BOM: &str = "\u{feff}";
const BOM_UTF8: &[u8] = &[0xef, 0xbb, 0xbf];
const BOM_UTF16_LE: &[u8] = &[0xff, 0xfe];
const BOM_UTF16_BE: &[u8] = &[0xfe, 0xff];
pub const SZ_INVALID_CHARS: &[char] = &['\n', '\r'];

pub const WINE_ESCAPES: &[(char, char)] = &[
    ('\0', '0'),
    ('\x07', 'a'),
    ('\x08', 'b'),
    ('\t', 't'),
    ('\n', 'n'),
    ('\x0b', 'v'),
    ('\x0c', 'f'),
    ('\r', 'r'),
    ('\x1b', 'e'),
];

pub fn wine_escape_char(point: u16) -> Option<char> {
    WINE_ESCAPES
        .iter()
        .find_map(|&(raw, escaped)| (raw as u16 == point).then_some(escaped))
}

pub fn wine_unescape_char(escaped: char) -> Option<char> {
    WINE_ESCAPES
        .iter()
        .find_map(|&(raw, esc)| (esc == escaped).then_some(raw))
}

pub fn utf16_bytes_to_str(bytes: Vec<u8>) -> Option<String> {
    let ws = WString::<LittleEndian>::from_utf16(bytes).ok()?;
    Some(ws.to_utf8().trim_end_matches('\0').to_string())
}

pub fn ascii_bytes_to_str(bytes: Vec<u8>) -> Option<String> {
    Some(String::from_utf8(bytes).ok()?.trim_end_matches('\0').to_string())
}

pub fn str_to_utf16_bytes(data: &str) -> Vec<u8> {
    let ws = WString::<LittleEndian>::from(data.trim_end_matches('\0'));
    let mut bytes = ws.into_bytes();
    bytes.push(0);
    bytes.push(0);
    bytes
}

pub fn str_to_ascii_bytes(data: &str) -> Vec<u8> {
    let mut bytes: Vec<_> = data.trim_end_matches('\0').chars().map(|c| c as u8).collect();
    bytes.push(0);
    bytes
}

pub fn read_bytes(bytes: Vec<u8>) -> Option<String> {
    if let Some(rest) = bytes.strip_prefix(BOM_UTF8) {
        return String::from_utf8(rest.to_vec()).ok();
    }

    if let Some(rest) = bytes.strip_prefix(BOM_UTF16_LE) {
        return WString::from_utf16le(rest.to_vec()).ok().map(|raw| raw.to_utf8());
    }

    if let Some(rest) = bytes.strip_prefix(BOM_UTF16_BE) {
        return WString::from_utf16be(rest.to_vec()).ok().map(|raw| raw.to_utf8());
    }

    if let Ok(raw) = String::from_utf8(bytes.clone()) {
        return Some(raw);
    }

    if let Ok(raw) = WString::from_utf16le(bytes.clone()) {
        return Some(raw.to_utf8());
    }

    if let Ok(raw) = WString::from_utf16be(bytes) {
        return Some(raw.to_utf8());
    }

    None
}

pub fn write_file<P: AsRef<Path>>(file: P, content: String, format: Format) -> Result<(), error::Write> {
    match format {
        Format::Regedit4 | Format::Wine2 => {
            std::fs::write(file, content)?;
        }
        Format::Regedit5 => {
            let content = format!("{BOM}{content}");
            let utf16 = WString::<LittleEndian>::from(&content);
            std::fs::write(file, utf16.as_bytes())?;
        }
    }

    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use utf16string::BigEndian;

    #[test]
    fn read_bytes_handles_utf8_and_utf16_boms() {
        let text = "Windows Registry Editor Version 5.00\n[日本語]\n";

        // UTF-8 without BOM
        assert_eq!(Some(text.to_string()), read_bytes(text.as_bytes().to_vec()));

        // UTF-8 with BOM
        let mut utf8_bom = BOM_UTF8.to_vec();
        utf8_bom.extend_from_slice(text.as_bytes());
        assert_eq!(Some(text.to_string()), read_bytes(utf8_bom));

        // UTF-16LE with BOM
        let mut utf16le_bom = BOM_UTF16_LE.to_vec();
        utf16le_bom.extend_from_slice(WString::<LittleEndian>::from(text).as_bytes());
        assert_eq!(Some(text.to_string()), read_bytes(utf16le_bom));

        // UTF-16BE with BOM
        let mut utf16be_bom = BOM_UTF16_BE.to_vec();
        utf16be_bom.extend_from_slice(WString::<BigEndian>::from(text).as_bytes());
        assert_eq!(Some(text.to_string()), read_bytes(utf16be_bom));

        // Invalid encoding
        assert_eq!(None, read_bytes(vec![0x80, 0x81, 0x82]));
    }
}
