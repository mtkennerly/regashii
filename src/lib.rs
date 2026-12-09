#![doc = include_str!("../README.md")]

mod deserialize;
pub mod error;
mod etc;
mod serialize;
pub mod wine;

use std::{
    collections::{BTreeMap, BTreeSet},
    path::Path,
};

/// Main struct for all *.reg file content.
#[derive(Debug, Default, Clone, PartialEq, Eq, PartialOrd, Ord)]
pub struct Registry {
    format: Format,
    keys: BTreeMap<KeyName, Key>,
    // Lowercase -> stored.
    key_names: BTreeMap<KeyName, KeyName>,
    wine_options: BTreeSet<wine::GlobalOption>,
}

impl Registry {
    /// Initialize with a specific format.
    pub fn new(format: Format) -> Self {
        Self {
            format,
            ..Default::default()
        }
    }

    /// Selected registry format.
    pub fn format(&self) -> Format {
        self.format
    }

    /// Stored keys.
    pub fn keys(&self) -> &BTreeMap<KeyName, Key> {
        &self.keys
    }

    /// Look up a key case-insensitively.
    pub fn get(&self, name: &KeyName) -> Option<&Key> {
        if let Some(key) = self.keys.get(name) {
            return Some(key);
        }

        let known = self.key_names.get(&name.to_lowercase())?;
        self.keys.get(known)
    }

    /// Stored Wine options.
    pub fn wine_options(&self) -> &BTreeSet<wine::GlobalOption> {
        &self.wine_options
    }

    /// Add or replace a key (method chain style).
    /// Will try to reuse an equivalent existing key name, if any.
    pub fn with(mut self, requested_name: impl Into<KeyName>, key: Key) -> Self {
        self.insert(requested_name.into(), key);
        self
    }

    /// Add or replace multiple keys at once.
    /// Will try to reuse an equivalent existing key name, if any.
    pub fn with_many<I, N>(mut self, pairs: I) -> Self
    where
        I: IntoIterator<Item = (N, Key)>,
        N: Into<KeyName>,
    {
        for (name, key) in pairs {
            self.insert(name.into(), key);
        }
        self
    }

    /// Add a Wine option (method chain style).
    pub fn with_wine_option(mut self, option: wine::GlobalOption) -> Self {
        self.insert_wine_option(option);
        self
    }

    /// Add or replace a key.
    /// Will try to reuse an equivalent existing key name, if any.
    pub fn insert(&mut self, requested_name: KeyName, key: Key) {
        let lookup = self.key_name(&requested_name);

        if let Some(mut stored) = self.keys.remove(&lookup) {
            let (name, key) = match (stored.kind, key.kind) {
                (_, KeyKind::Delete) => (requested_name, Key::deleted()),
                (_, KeyKind::Replace) | (KeyKind::Delete, KeyKind::Add) => (
                    requested_name,
                    Key {
                        kind: KeyKind::Replace,
                        ..key
                    },
                ),
                (KeyKind::Add | KeyKind::Replace, KeyKind::Add) => {
                    for (value_name, value) in key.values {
                        stored.insert(value_name, value);
                    }
                    for option in key.wine_options {
                        stored.insert_wine_option(option);
                    }
                    if key.addendum.is_some() {
                        stored.addendum = key.addendum;
                    }

                    (lookup, stored)
                }
            };

            self.insert_key(name, key);
        } else {
            self.insert_key(lookup, key);
        }
    }

    /// Remove a key.
    pub fn remove(&mut self, requested_name: &KeyName) {
        let lookup = self.key_name(requested_name);

        self.keys.remove(&lookup);
        self.key_names.remove(&lookup.to_lowercase());
    }

    /// Add a Wine option.
    /// Replaces any existing option of the same singleton variant (`Arch`).
    pub fn insert_wine_option(&mut self, option: wine::GlobalOption) {
        if matches!(option, wine::GlobalOption::Arch(_)) {
            self.wine_options.retain(|x| !matches!(x, wine::GlobalOption::Arch(_)));
        }
        self.wine_options.insert(option);
    }

    /// Remove a Wine option.
    pub fn remove_wine_option(&mut self, option: &wine::GlobalOption) {
        self.wine_options.remove(option);
    }

    /// Reuse an equivalent existing key name or normalize the requested one.
    /// Capitalization and trailing backslashes don't matter,
    /// but whitespace is significant.
    pub fn key_name(&self, requested: &KeyName) -> KeyName {
        if self.keys.contains_key(requested) {
            return requested.clone();
        }

        if let Some(known) = self.key_names.get(&requested.to_lowercase()) {
            return known.clone();
        }

        requested.clone()
    }

    /// Read a *.reg file.
    pub fn deserialize_file<P: AsRef<Path>>(file: P) -> Result<Self, error::Read> {
        let bytes = std::fs::read(file)?;

        let Some(raw) = etc::read_bytes(bytes) else {
            return Err(error::Read::UnsupportedEncoding);
        };

        Ok(Self::deserialize(&raw)?)
    }

    /// Parse the content of a *.reg file.
    pub fn deserialize(raw: &str) -> Result<Self, error::Deserialize> {
        use deserialize::Element;

        let mut out = Self::default();

        let (format, elements) = deserialize::registry(raw)?;
        out.format = format;

        let mut current_key_name = None;
        let mut current_key = None;

        for element in elements {
            match element {
                Element::Key(key_name, key) => {
                    if let (Some(n), Some(k)) = (current_key_name, current_key) {
                        out.insert(n, k);
                    }

                    current_key_name = Some(key_name);
                    current_key = Some(key);
                }
                Element::Value(value_name, value) => {
                    if let Some(key) = current_key.as_mut()
                        && key.kind != KeyKind::Delete
                    {
                        key.insert(value_name, Value::from_raw(value, out.format));
                    }
                }
                Element::WineGlobalOption(option) => {
                    out.insert_wine_option(option);
                }
                Element::WineKeyOption(option) => {
                    if let Some(key) = current_key.as_mut()
                        && key.kind != KeyKind::Delete
                    {
                        key.insert_wine_option(option);
                    }
                }
                Element::Comment | Element::Blank => continue,
            }
        }

        if let (Some(n), Some(k)) = (current_key_name, current_key) {
            out.insert(n, k);
        }

        Ok(out)
    }

    /// Serialize content for a *.reg file.
    pub fn serialize(&self) -> String {
        let mut parts = vec![serialize::format(self.format).to_string()];

        if self.format.is_wine() {
            let wine_options = serialize::wine_global_options(&self.wine_options);
            if !wine_options.is_empty() {
                parts.push("\n".to_string());
                parts.push(wine_options.join("\n"));
            }
        }

        for (name, key) in &self.keys {
            parts.push("\n\n".to_string());
            parts.push(serialize::key(name, key, self.format));
        }

        parts.push("\n".to_string());
        parts.join("")
    }

    /// Write a *.reg file.
    /// The output encoding will depend on the selected `Format`,
    /// to match Regedit's behavior:
    ///
    /// * `Format::Regedit5` => UTF-16
    /// * `Format::Regedit4` => UTF-8
    /// * `Format::Wine2` => UTF-8
    pub fn serialize_file<P: AsRef<Path>>(&self, file: P) -> Result<(), error::Write> {
        etc::write_file(file, self.serialize(), self.format)
    }

    fn insert_key(&mut self, name: KeyName, key: Key) {
        self.key_names.insert(name.to_lowercase(), name.clone());
        self.keys.insert(name, key);
    }

    /// Apply the changes defined in another registry.
    ///
    /// If both registries use a Wine format,
    /// then Wine options from the patch registry are merged into the base registry
    /// (replacing any conflicting `Arch`, `Time`, or `Class` option while preserving other options).
    /// Otherwise, Wine options are ignored.
    ///
    /// Likewise, addenda from the patch take precedence,
    /// but we won't remove addenda if the patch doesn't have any.
    pub fn apply(&mut self, other: Self) {
        let wine = self.format.is_wine() && other.format.is_wine();

        for (key_name, key) in other.keys {
            match key.kind {
                KeyKind::Add => {
                    let lookup = self.key_name(&key_name);
                    match self.keys.get_mut(&lookup) {
                        Some(stored) => {
                            stored.apply(key, wine);
                        }
                        None => {
                            let mut new_key = Key::new();
                            new_key.apply(key, wine);
                            self.insert(key_name, new_key);
                        }
                    }
                }
                KeyKind::Replace => {
                    self.remove(&key_name);

                    let mut new_key = Key::new();
                    new_key.apply(key, wine);
                    self.insert(key_name, new_key);
                }
                KeyKind::Delete => {
                    self.remove(&key_name);
                }
            }
        }

        if wine {
            for option in other.wine_options {
                self.insert_wine_option(option);
            }
        }
    }
}

/// Serialization format.
#[derive(Debug, Default, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub enum Format {
    /// This corresponds to Regedit's "registration files (*.reg)" option.
    #[default]
    Regedit5,
    /// This corresponds to Regedit's "Win9x/NT4 registration files (*.reg)" option.
    Regedit4,
    /// This corresponds to the format used by Wine on Linux.
    ///
    /// Wine does not recommend directly editing its registry files,
    /// so use this at your own discretion.
    Wine2,
}

impl Format {
    pub const REGEDIT_5: &'static str = "Windows Registry Editor Version 5.00";
    pub const REGEDIT_4: &'static str = "REGEDIT4";
    pub const WINE_2: &'static str = "WINE REGISTRY Version 2";

    pub fn raw(self) -> &'static str {
        match self {
            Self::Regedit5 => Self::REGEDIT_5,
            Self::Regedit4 => Self::REGEDIT_4,
            Self::Wine2 => Self::WINE_2,
        }
    }

    fn is_wine(&self) -> bool {
        match self {
            Format::Regedit5 | Format::Regedit4 => false,
            Format::Wine2 => true,
        }
    }
}

/// A registry key name.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct KeyName(String);

impl KeyName {
    /// This will normalize multiple consecutive backslashes to a single backslash,
    /// and it will remove any trailing backslashes.
    pub fn new(raw: impl AsRef<str> + ToString) -> Self {
        let mut normalized = raw.as_ref().trim_end_matches('\\').to_string();

        while normalized.contains(r"\\") {
            normalized = normalized.replace(r"\\", r"\");
        }

        Self(normalized)
    }

    pub fn raw(&self) -> &str {
        &self.0
    }

    fn to_lowercase(&self) -> Self {
        Self(self.0.to_lowercase())
    }
}

impl From<String> for KeyName {
    fn from(value: String) -> Self {
        Self::new(value)
    }
}

impl From<&str> for KeyName {
    fn from(value: &str) -> Self {
        Self::new(value)
    }
}

#[derive(Debug, Default, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub enum KeyKind {
    #[default]
    /// This key should be added to the registry.
    Add,
    /// This key should be first deleted and then added to the registry.
    Replace,
    /// This key should be deleted from the registry.
    Delete,
}

/// Representation of a `[registry\key]` section.
#[derive(Debug, Default, Clone, PartialEq, Eq, PartialOrd, Ord)]
pub struct Key {
    kind: KeyKind,
    values: BTreeMap<ValueName, Value>,
    // Lowercase -> stored.
    value_names: BTreeMap<ValueName, ValueName>,
    /// Any extra content after the key name's closing bracket.
    /// Wine uses this to store the modified time.
    addendum: Option<String>,
    wine_options: BTreeSet<wine::KeyOption>,
}

impl Key {
    /// Initialize a default `KeyKind::Add` variant.
    pub fn new() -> Self {
        Self::default()
    }

    /// Initialize a default `KeyKind::Replace` variant.
    pub fn replaced() -> Self {
        Self {
            kind: KeyKind::Replace,
            ..Default::default()
        }
    }

    /// Initialize a default `KeyKind::Delete` variant.
    pub fn deleted() -> Self {
        Self {
            kind: KeyKind::Delete,
            ..Default::default()
        }
    }

    /// This key's kind.
    pub fn kind(&self) -> KeyKind {
        self.kind
    }

    /// This key's values.
    pub fn values(&self) -> &BTreeMap<ValueName, Value> {
        &self.values
    }

    /// Look up a value case-insensitively.
    pub fn get(&self, name: &ValueName) -> Option<&Value> {
        if let Some(value) = self.values.get(name) {
            return Some(value);
        }

        let known = self.value_names.get(&name.to_lowercase())?;
        self.values.get(known)
    }

    /// This key's addendum (text after key name).
    pub fn addendum(&self) -> Option<&String> {
        self.addendum.as_ref()
    }

    /// This key's Wine options.
    pub fn wine_options(&self) -> &BTreeSet<wine::KeyOption> {
        &self.wine_options
    }

    /// Add or replace a value (method chain style).
    /// Will try to reuse an equivalent existing value name, if any.
    pub fn with(mut self, name: impl Into<ValueName>, value: Value) -> Self {
        self.insert(name.into(), value);
        self
    }

    /// Add or replace multiple values at once.
    /// Will try to reuse an equivalent existing value name, if any.
    pub fn with_many<I, N>(mut self, pairs: I) -> Self
    where
        I: IntoIterator<Item = (N, Value)>,
        N: Into<ValueName>,
    {
        for (name, key) in pairs {
            self.insert(name.into(), key);
        }
        self
    }

    /// Add an addendum after the key name (method chain style).
    pub fn with_addendum(mut self, addendum: String) -> Self {
        self.set_addendum(Some(addendum));
        self
    }

    /// Add a Wine option (method chain style).
    pub fn with_wine_option(mut self, option: wine::KeyOption) -> Self {
        self.insert_wine_option(option);
        self
    }

    /// Add or replace a value.
    /// Will try to reuse an equivalent existing value name, if any.
    pub fn insert(&mut self, requested_name: ValueName, value: Value) {
        let lookup = self.value_name(&requested_name);

        if let Some((stored_name, stored)) = self.values.remove_entry(&lookup) {
            if stored == Value::Delete || value == Value::Delete {
                self.insert_value(requested_name, value);
            } else {
                self.insert_value(stored_name, value);
            }
        } else {
            self.insert_value(lookup, value);
        }
    }

    /// Remove a value.
    pub fn remove(&mut self, requested_name: &ValueName) {
        let lookup = self.value_name(requested_name);

        self.values.remove(&lookup);
        self.value_names.remove(&lookup.to_lowercase());
    }

    /// Add an addendum after the key name.
    pub fn set_addendum(&mut self, addendum: Option<String>) {
        self.addendum = addendum;
    }

    /// Add a Wine option.
    /// Replaces any existing option of the same singleton variant (`Time`, `Class`).
    pub fn insert_wine_option(&mut self, option: wine::KeyOption) {
        match &option {
            wine::KeyOption::Time(_) => {
                self.wine_options.retain(|x| !matches!(x, wine::KeyOption::Time(_)));
            }
            wine::KeyOption::Class(_) => {
                self.wine_options.retain(|x| !matches!(x, wine::KeyOption::Class(_)));
            }
            wine::KeyOption::Link | wine::KeyOption::Other(_) => {}
        }
        self.wine_options.insert(option);
    }

    /// Remove a Wine option.
    pub fn remove_wine_option(&mut self, option: &wine::KeyOption) {
        self.wine_options.remove(option);
    }

    /// Reuse an equivalent existing value name or normalize the requested one.
    /// Capitalization doesn't matter.
    pub fn value_name<'a>(&'a self, name: &'a ValueName) -> ValueName {
        if self.values.contains_key(name) {
            return name.clone();
        }

        if let Some(known) = self.value_names.get(&name.to_lowercase()) {
            return known.clone();
        }

        name.clone()
    }

    fn insert_value(&mut self, name: ValueName, key: Value) {
        self.value_names.insert(name.to_lowercase(), name.clone());
        self.values.insert(name, key);
    }

    /// Apply the changes defined in another key.
    fn apply(&mut self, other: Self, wine: bool) {
        for (value_name, value) in other.values {
            match value {
                Value::Delete => {
                    self.remove(&value_name);
                }
                value => {
                    self.insert(value_name, value);
                }
            }
        }

        if other.addendum.is_some() {
            self.addendum = other.addendum;
        }

        if wine {
            for option in other.wine_options {
                self.insert_wine_option(option);
            }
        }
    }
}

/// A registry value name.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum ValueName {
    /// The unnamed default value (`@`).
    Default,
    /// A named value.
    Named(String),
}

impl ValueName {
    /// Initializes a `ValueName::Named` variant.
    pub fn named(name: impl Into<String>) -> Self {
        Self::Named(name.into())
    }

    pub fn raw(&self) -> &str {
        match self {
            Self::Default => "@",
            Self::Named(name) => name,
        }
    }

    fn to_lowercase(&self) -> Self {
        match self {
            Self::Default => Self::Default,
            Self::Named(name) => Self::Named(name.to_lowercase()),
        }
    }
}

impl From<String> for ValueName {
    fn from(value: String) -> Self {
        Self::Named(value)
    }
}

impl From<&str> for ValueName {
    fn from(value: &str) -> Self {
        Self::Named(value.to_string())
    }
}

/// A low-level representation of a serialized registry value.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
enum RawValue {
    /// This value should be deleted.
    Delete,
    /// A string value.
    Sz(String),
    /// A string value used by Wine.
    Str { kind: Kind, data: String },
    /// A dword value
    Dword(u32),
    /// A value represented as hexadecimal numbers.
    /// This is used for most types.
    Hex { kind: Kind, bytes: Vec<u8> },
}

/// A high-level representation of a registry value.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
pub enum Value {
    Delete,
    Sz(String),
    ExpandSz(String),
    Binary(Vec<u8>),
    Dword(u32),
    DwordBigEndian(u32),
    // Link
    MultiSz(Vec<String>),
    // ResourceList
    // FullResourceList
    // ResourceRequirementsList
    Qword(u64),
    Hex { kind: Kind, bytes: Vec<u8> },
}

impl Value {
    fn from_raw(value: RawValue, format: Format) -> Self {
        match value {
            RawValue::Delete => Self::Delete,
            RawValue::Sz(x) => Self::Sz(x),
            RawValue::Str { kind, data } => match kind {
                Kind::Sz => Self::Sz(data),
                Kind::ExpandSz => Self::ExpandSz(data),
                Kind::MultiSz => Self::MultiSz(
                    data.split('\0')
                        .filter(|x| !x.is_empty())
                        .map(|x| x.to_string())
                        .collect(),
                ),
                _ => Self::Hex {
                    kind,
                    bytes: etc::str_to_utf16_bytes(&data),
                },
            },
            RawValue::Dword(x) => Self::Dword(x),
            RawValue::Hex { kind, bytes } => {
                let fallback = Self::Hex {
                    kind,
                    bytes: bytes.clone(),
                };

                macro_rules! fallback {
                    ($maybe:expr) => {
                        match $maybe {
                            Some(x) => x,
                            None => {
                                return fallback;
                            }
                        }
                    };
                }

                match kind {
                    Kind::None
                    | Kind::Link
                    | Kind::ResourceList
                    | Kind::FullResourceList
                    | Kind::ResourceRequirementsList
                    | Kind::Unknown(_) => fallback,
                    Kind::Sz => match format {
                        Format::Regedit5 | Format::Wine2 => Self::Sz(fallback!(etc::utf16_bytes_to_str(bytes))),
                        Format::Regedit4 => Self::Sz(fallback!(etc::ascii_bytes_to_str(bytes))),
                    },
                    Kind::ExpandSz => match format {
                        Format::Regedit5 | Format::Wine2 => Self::ExpandSz(fallback!(etc::utf16_bytes_to_str(bytes))),
                        Format::Regedit4 => Self::ExpandSz(fallback!(etc::ascii_bytes_to_str(bytes))),
                    },
                    Kind::Binary => Self::Binary(bytes),
                    Kind::Dword => {
                        if bytes.len() != 4 {
                            return fallback;
                        }
                        let x = u32::from_le_bytes(fallback!(bytes[0..4].try_into().ok()));
                        Self::Dword(x)
                    }
                    Kind::DwordBigEndian => {
                        if bytes.len() != 4 {
                            return fallback;
                        }
                        let x = u32::from_be_bytes(fallback!(bytes[0..4].try_into().ok()));
                        Self::DwordBigEndian(x)
                    }
                    Kind::MultiSz => {
                        let flat = match format {
                            Format::Regedit5 | Format::Wine2 => {
                                fallback!(etc::utf16_bytes_to_str(bytes))
                            }
                            Format::Regedit4 => {
                                fallback!(etc::ascii_bytes_to_str(bytes))
                            }
                        };

                        let split: Vec<_> = flat
                            .split('\0')
                            .filter(|x| !x.is_empty())
                            .map(|x| x.to_string())
                            .collect();

                        Self::MultiSz(split)
                    }
                    Kind::Qword => {
                        if bytes.len() != 8 {
                            return fallback;
                        }
                        let x = u64::from_le_bytes(fallback!(bytes[0..8].try_into().ok()));
                        Self::Qword(x)
                    }
                }
            }
        }
    }

    fn into_raw(self, format: Format) -> RawValue {
        match self {
            Value::Delete => RawValue::Delete,
            Value::Sz(x) => match format {
                Format::Regedit5 => {
                    if x.contains(etc::SZ_INVALID_CHARS) {
                        RawValue::Hex {
                            kind: Kind::Sz,
                            bytes: etc::str_to_utf16_bytes(&x),
                        }
                    } else {
                        RawValue::Sz(x)
                    }
                }
                Format::Regedit4 => {
                    if x.contains(etc::SZ_INVALID_CHARS) {
                        RawValue::Hex {
                            kind: Kind::Sz,
                            bytes: etc::str_to_ascii_bytes(&x),
                        }
                    } else {
                        let ascii: String = x.chars().map(|c| if c.is_ascii() { c } else { '?' }).collect();
                        RawValue::Sz(ascii)
                    }
                }
                Format::Wine2 => RawValue::Sz(x),
            },
            Value::ExpandSz(x) => match format {
                Format::Regedit5 => RawValue::Hex {
                    kind: Kind::ExpandSz,
                    bytes: etc::str_to_utf16_bytes(&x),
                },
                Format::Regedit4 => RawValue::Hex {
                    kind: Kind::ExpandSz,
                    bytes: etc::str_to_ascii_bytes(&x),
                },
                Format::Wine2 => RawValue::Str {
                    kind: Kind::ExpandSz,
                    data: x,
                },
            },
            Value::Binary(bytes) => RawValue::Hex {
                kind: Kind::Binary,
                bytes,
            },
            Value::Dword(x) => RawValue::Dword(x),
            Value::DwordBigEndian(x) => RawValue::Hex {
                kind: Kind::DwordBigEndian,
                bytes: x.to_be_bytes().to_vec(),
            },
            Value::MultiSz(xs) => {
                if format.is_wine() {
                    let mut data = String::new();
                    for x in xs {
                        let x = x.trim_end_matches('\0');
                        if x.is_empty() {
                            continue;
                        }
                        data.push_str(x);
                        data.push('\0');
                    }
                    return RawValue::Str {
                        kind: Kind::MultiSz,
                        data,
                    };
                }

                let mut bytes = vec![];

                for x in xs {
                    if x.is_empty() {
                        continue;
                    }

                    match format {
                        Format::Regedit5 => {
                            bytes.extend(etc::str_to_utf16_bytes(&x));
                        }
                        Format::Regedit4 => {
                            bytes.extend(etc::str_to_ascii_bytes(&x));
                        }
                        Format::Wine2 => unreachable!(),
                    }
                }

                match format {
                    Format::Regedit5 => {
                        bytes.push(0);
                        bytes.push(0);
                    }
                    Format::Regedit4 => {
                        bytes.push(0);
                    }
                    Format::Wine2 => unreachable!(),
                }

                RawValue::Hex {
                    kind: Kind::MultiSz,
                    bytes,
                }
            }
            Value::Qword(x) => {
                let bytes = x.to_le_bytes().to_vec();
                RawValue::Hex {
                    kind: Kind::Qword,
                    bytes,
                }
            }
            Value::Hex { kind, bytes } => RawValue::Hex { kind, bytes },
        }
    }
}

/// Registry value types.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub enum Kind {
    None,
    Sz,
    ExpandSz,
    Binary,
    Dword,
    DwordBigEndian,
    Link,
    MultiSz,
    ResourceList,
    FullResourceList,
    ResourceRequirementsList,
    Qword,
    Unknown(u8),
}

impl From<u8> for Kind {
    fn from(value: u8) -> Self {
        match value {
            0 => Self::None,
            1 => Self::Sz,
            2 => Self::ExpandSz,
            3 => Self::Binary,
            4 => Self::Dword,
            5 => Self::DwordBigEndian,
            6 => Self::Link,
            7 => Self::MultiSz,
            8 => Self::ResourceList,
            9 => Self::FullResourceList,
            10 => Self::ResourceRequirementsList,
            11 => Self::Qword,
            x => Self::Unknown(x),
        }
    }
}

impl From<Kind> for u8 {
    fn from(value: Kind) -> Self {
        match value {
            Kind::None => 0,
            Kind::Sz => 1,
            Kind::ExpandSz => 2,
            Kind::Binary => 3,
            Kind::Dword => 4,
            Kind::DwordBigEndian => 5,
            Kind::Link => 6,
            Kind::MultiSz => 7,
            Kind::ResourceList => 8,
            Kind::FullResourceList => 9,
            Kind::ResourceRequirementsList => 10,
            Kind::Qword => 11,
            Kind::Unknown(x) => x,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use pretty_assertions::assert_eq;

    #[test]
    fn key_name() {
        assert_eq!(KeyName(r"foo".to_string()), KeyName::new(r"foo"));
        assert_eq!(KeyName(r"foo".to_string()), KeyName::new(r"foo\"));
        assert_eq!(KeyName(r"foo\bar".to_string()), KeyName::new(r"foo\bar"));
        assert_eq!(KeyName(r"foo\bar".to_string()), KeyName::new(r"foo\\bar"));
    }

    #[test]
    fn simple_regedit5() {
        let registry = Registry::deserialize_file("tests/simple-regedit5.reg").unwrap();

        let deserialized = Registry::new(Format::Regedit5)
            .with(r"HKEY_CURRENT_USER\Software\regashii\remove", Key::deleted())
            .with(
                r"HKEY_CURRENT_USER\Software\regashii\simple",
                Key::new()
                    .with(ValueName::Default, Value::Sz("default".to_string()))
                    .with("sz-a", Value::Sz("a".to_string()))
                    .with("dword-1", Value::Dword(1))
                    .with("binary-a", Value::Binary(vec![0x61]))
                    .with("remove", Value::Delete),
            );

        assert_eq!(deserialized, registry);

        assert_eq!(
            r#"
Windows Registry Editor Version 5.00

[-HKEY_CURRENT_USER\Software\regashii\remove]

[HKEY_CURRENT_USER\Software\regashii\simple]
@="default"
"binary-a"=hex:61
"dword-1"=dword:00000001
"remove"=-
"sz-a"="a"
"#
            .trim_start(),
            deserialized.serialize()
        );
    }

    #[test]
    fn simple_regedit4() {
        let registry = Registry::deserialize_file("tests/simple-regedit4.reg").unwrap();

        let deserialized = Registry::new(Format::Regedit4)
            .with(r"HKEY_CURRENT_USER\Software\regashii\remove", Key::deleted())
            .with(
                r"HKEY_CURRENT_USER\Software\regashii\simple",
                Key::new()
                    .with(ValueName::Default, Value::Sz("default".to_string()))
                    .with("sz-a", Value::Sz("a".to_string()))
                    .with("dword-1", Value::Dword(1))
                    .with("binary-a", Value::Binary(vec![0x61]))
                    .with("remove", Value::Delete),
            );

        assert_eq!(deserialized, registry);

        assert_eq!(
            r#"
REGEDIT4

[-HKEY_CURRENT_USER\Software\regashii\remove]

[HKEY_CURRENT_USER\Software\regashii\simple]
@="default"
"binary-a"=hex:61
"dword-1"=dword:00000001
"remove"=-
"sz-a"="a"
"#
            .trim_start(),
            deserialized.serialize()
        );
    }

    #[test]
    fn complex_regedit5() {
        let registry = Registry::deserialize_file("tests/complex-regedit5.reg").unwrap();

        let deserialized = Registry::new(Format::Regedit5).with(
            r"HKEY_CURRENT_USER\Software\regashii\complex",
            Key::new()
                .with("binary-a", Value::Binary(vec![0x61]))
                .with("binary-a-b", Value::Binary(vec![0x61, 0x62]))
                .with("dword-0", Value::Dword(0))
                .with("dword-255", Value::Dword(255))
                .with("expand-sz", Value::ExpandSz("".to_string()))
                .with("expand-sz-a", Value::ExpandSz("a".to_string()))
                .with("multi-sz", Value::MultiSz(vec![]))
                .with("multi-sz-a", Value::MultiSz(vec!["a".to_string()]))
                .with("multi-sz-a-b", Value::MultiSz(vec!["a".to_string(), "b".to_string()]))
                .with("qword-0", Value::Qword(0))
                .with("qword-255", Value::Qword(255))
                .with("sz-a", Value::Sz("a".to_string()))
                .with(r#"sz-sp\ec"ial"#, Value::Sz(r#"sp\ec"ial"#.to_string())),
        );

        assert_eq!(deserialized, registry);

        assert_eq!(
            r#"
Windows Registry Editor Version 5.00

[HKEY_CURRENT_USER\Software\regashii\complex]
"binary-a"=hex:61
"binary-a-b"=hex:61,62
"dword-0"=dword:00000000
"dword-255"=dword:000000ff
"expand-sz"=hex(2):00,00
"expand-sz-a"=hex(2):61,00,00,00
"multi-sz"=hex(7):00,00
"multi-sz-a"=hex(7):61,00,00,00,00,00
"multi-sz-a-b"=hex(7):61,00,00,00,62,00,00,00,00,00
"qword-0"=hex(b):00,00,00,00,00,00,00,00
"qword-255"=hex(b):ff,00,00,00,00,00,00,00
"sz-a"="a"
"sz-sp\\ec\"ial"="sp\\ec\"ial"
"#
            .trim_start(),
            deserialized.serialize()
        );
    }

    #[test]
    fn complex_regedit4() {
        let registry = Registry::deserialize_file("tests/complex-regedit4.reg").unwrap();

        let deserialized = Registry::new(Format::Regedit4).with(
            r"HKEY_CURRENT_USER\Software\regashii\complex",
            Key::new()
                .with("binary-a", Value::Binary(vec![0x61]))
                .with("binary-a-b", Value::Binary(vec![0x61, 0x62]))
                .with("dword-0", Value::Dword(0))
                .with("dword-255", Value::Dword(255))
                .with("expand-sz", Value::ExpandSz("".to_string()))
                .with("expand-sz-a", Value::ExpandSz("a".to_string()))
                .with("multi-sz", Value::MultiSz(vec![]))
                .with("multi-sz-a", Value::MultiSz(vec!["a".to_string()]))
                .with("multi-sz-a-b", Value::MultiSz(vec!["a".to_string(), "b".to_string()]))
                .with("qword-0", Value::Qword(0))
                .with("qword-255", Value::Qword(255))
                .with("sz-a", Value::Sz("a".to_string()))
                .with(r#"sz-sp\ec"ial"#, Value::Sz(r#"sp\ec"ial"#.to_string())),
        );

        assert_eq!(deserialized, registry);

        assert_eq!(
            r#"
REGEDIT4

[HKEY_CURRENT_USER\Software\regashii\complex]
"binary-a"=hex:61
"binary-a-b"=hex:61,62
"dword-0"=dword:00000000
"dword-255"=dword:000000ff
"expand-sz"=hex(2):00
"expand-sz-a"=hex(2):61,00
"multi-sz"=hex(7):00
"multi-sz-a"=hex(7):61,00,00
"multi-sz-a-b"=hex(7):61,00,62,00,00
"qword-0"=hex(b):00,00,00,00,00,00,00,00
"qword-255"=hex(b):ff,00,00,00,00,00,00,00
"sz-a"="a"
"sz-sp\\ec\"ial"="sp\\ec\"ial"
"#
            .trim_start(),
            deserialized.serialize()
        );
    }

    #[test]
    fn japanese_regedit5() {
        let registry = Registry::deserialize_file("tests/japanese-regedit5.reg").unwrap();

        let deserialized = Registry::new(Format::Regedit5).with(
            r"HKEY_CURRENT_USER\Software\regashii\日本語",
            Key::new()
                .with("expand-sz", Value::ExpandSz("あ".to_string()))
                .with("multi-sz-1", Value::MultiSz(vec!["あ".to_string()]))
                .with("multi-sz-2", Value::MultiSz(vec!["あ".to_string(), "い".to_string()]))
                .with("sz-あ", Value::Sz("あ".to_string())),
        );

        assert_eq!(deserialized, registry);

        assert_eq!(
            r#"
Windows Registry Editor Version 5.00

[HKEY_CURRENT_USER\Software\regashii\日本語]
"expand-sz"=hex(2):42,30,00,00
"multi-sz-1"=hex(7):42,30,00,00,00,00
"multi-sz-2"=hex(7):42,30,00,00,44,30,00,00,00,00
"sz-あ"="あ"
"#
            .trim_start(),
            deserialized.serialize()
        );
    }

    #[test]
    fn japanese_regedit4() {
        let registry = Registry::new(Format::Regedit4).with(
            r"HKEY_CURRENT_USER\Software\regashii\japanese",
            Key::new()
                .with("expand-sz", Value::ExpandSz("あ".to_string()))
                .with("multi-sz-1", Value::MultiSz(vec!["あ".to_string()]))
                .with("multi-sz-2", Value::MultiSz(vec!["あ".to_string(), "い".to_string()]))
                .with("sz", Value::Sz("あ".to_string())),
        );

        assert_eq!(
            r#"
REGEDIT4

[HKEY_CURRENT_USER\Software\regashii\japanese]
"expand-sz"=hex(2):42,00
"multi-sz-1"=hex(7):42,00,00
"multi-sz-2"=hex(7):42,00,44,00,00
"sz"="?"
"#
            .trim_start(),
            registry.serialize()
        );
    }

    #[test]
    fn multi_sz_separation_regedit5() {
        let registry = Registry::deserialize_file("tests/multi-sz-separation-regedit5.reg").unwrap();

        let deserialized = Registry::new(Format::Regedit5).with(
            r"HKEY_CURRENT_USER\Software\regashii\multi-sz-separation",
            Key::new()
                .with("a", Value::MultiSz(vec!["a".to_string()]))
                .with("a-_", Value::MultiSz(vec!["a".to_string()]))
                .with("a-b", Value::MultiSz(vec!["a".to_string(), "b".to_string()]))
                .with("a-b-_", Value::MultiSz(vec!["a".to_string(), "b".to_string()]))
                .with("a-_-b", Value::MultiSz(vec!["a".to_string(), "b".to_string()])),
        );

        assert_eq!(deserialized, registry);

        assert_eq!(
            r#"
Windows Registry Editor Version 5.00

[HKEY_CURRENT_USER\Software\regashii\multi-sz-separation]
"a"=hex(7):61,00,00,00,00,00
"a-_"=hex(7):61,00,00,00,00,00
"a-_-b"=hex(7):61,00,00,00,62,00,00,00,00,00
"a-b"=hex(7):61,00,00,00,62,00,00,00,00,00
"a-b-_"=hex(7):61,00,00,00,62,00,00,00,00,00
"#
            .trim_start(),
            deserialized.serialize()
        );
    }

    #[test]
    fn multi_sz_separation_regedit4() {
        let registry = Registry::deserialize_file("tests/multi-sz-separation-regedit4.reg").unwrap();

        let deserialized = Registry::new(Format::Regedit4).with(
            r"HKEY_CURRENT_USER\Software\regashii\multi-sz-separation",
            Key::new()
                .with("a", Value::MultiSz(vec!["a".to_string()]))
                .with("a-_", Value::MultiSz(vec!["a".to_string()]))
                .with("a-b", Value::MultiSz(vec!["a".to_string(), "b".to_string()]))
                .with("a-b-_", Value::MultiSz(vec!["a".to_string(), "b".to_string()]))
                .with("a-_-b", Value::MultiSz(vec!["a".to_string(), "b".to_string()])),
        );

        assert_eq!(deserialized, registry);

        assert_eq!(
            r#"
REGEDIT4

[HKEY_CURRENT_USER\Software\regashii\multi-sz-separation]
"a"=hex(7):61,00,00
"a-_"=hex(7):61,00,00
"a-_-b"=hex(7):61,00,62,00,00
"a-b"=hex(7):61,00,62,00,00
"a-b-_"=hex(7):61,00,62,00,00
"#
            .trim_start(),
            deserialized.serialize()
        );
    }

    #[test]
    fn repetition_regedit5() {
        let registry = Registry::deserialize_file("tests/repetition-regedit5.reg").unwrap();

        let deserialized = Registry::new(Format::Regedit5)
            .with(
                r"HKEY_CURRENT_USER\Software\regashii\repeated-kEy",
                Key::replaced()
                    .with("bar", Value::Sz("2".to_string()))
                    .with("baz", Value::Sz("3".to_string())),
            )
            .with(
                r"HKEY_CURRENT_USER\Software\regashii\repeated-value",
                Key::new().with("fOo", Value::Sz("3".to_string())),
            );

        assert_eq!(deserialized, registry);

        assert_eq!(
            r#"
Windows Registry Editor Version 5.00

[-HKEY_CURRENT_USER\Software\regashii\repeated-kEy]

[HKEY_CURRENT_USER\Software\regashii\repeated-kEy]
"bar"="2"
"baz"="3"

[HKEY_CURRENT_USER\Software\regashii\repeated-value]
"fOo"="3"
"#
            .trim_start(),
            deserialized.serialize()
        );
    }

    #[test]
    fn irregular_regedit5() {
        let registry = Registry::deserialize_file("tests/irregular-regedit5.reg").unwrap();

        let deserialized = Registry::new(Format::Regedit5).with(
            r#"HKEY_CURRENT_USER\Software\regashii\irre]";gular"#,
            Key::new()
                .with_addendum("addendum".to_string())
                .with(ValueName::Default, Value::Sz("".to_string()))
                .with(
                    "dword",
                    Value::Hex {
                        kind: Kind::Dword,
                        bytes: vec![0],
                    },
                )
                .with("sz-line-break", Value::Sz("a\nb".to_string()))
                .with("hex-continuations", Value::Binary(vec![0, 1, 2]))
                .with(
                    "hex-continuations-with-long-name ............................................ end",
                    Value::Binary(vec![
                        0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20, 21, 22, 23, 24, 25,
                        26, 27, 28, 29, 30, 31,
                    ]),
                )
                .with("semi;colons", Value::Sz("and\"quotes;".to_string())),
        );

        assert_eq!(deserialized, registry);

        assert_eq!(
            r#"
Windows Registry Editor Version 5.00

[HKEY_CURRENT_USER\Software\regashii\irre]";gular] addendum
@=""
"dword"=hex(4):00
"hex-continuations"=hex:00,01,02
"hex-continuations-with-long-name ............................................ end"=hex:00,\
  01,02,03,04,05,06,07,08,09,0a,0b,0c,0d,0e,0f,10,11,12,13,14,15,16,17,18,19,\
  1a,1b,1c,1d,1e,1f
"semi;colons"="and\"quotes;"
"sz-line-break"=hex(1):61,00,0a,00,62,00,00,00
"#
            .trim_start(),
            deserialized.serialize()
        );
    }

    #[test]
    fn wine_v2() {
        let registry = Registry::deserialize_file("tests/wine-v2.reg").unwrap();

        let deserialized = Registry::new(Format::Wine2)
            .with_wine_option(wine::GlobalOption::Arch("win32".to_string()))
            .with(
                r"Software\regashii\wine",
                Key::new()
                    .with_addendum("1729718050".to_string())
                    .with_wine_option(wine::KeyOption::Time("1db259080cb98c4".to_string()))
                    .with_wine_option(wine::KeyOption::Class("foo".to_string()))
                    .with(ValueName::Default, Value::Sz("".to_string()))
                    .with("binary-a", Value::Binary(vec![0x61]))
                    .with("dword-1", Value::Dword(1))
                    .with("multi-sz-a-b", Value::MultiSz(vec!["a".to_string(), "b".to_string()]))
                    .with("expand-sz-a", Value::ExpandSz("a".to_string()))
                    .with("sz-a", Value::Sz("a".to_string()))
                    .with("sz-empty", Value::Sz("".to_string()))
                    .with("sz-str", Value::Sz("x".to_string())),
            )
            .with(
                r"Software\regashii\日本語",
                Key::new().with("sz-あ", Value::Sz("あ".to_string())),
            )
            .with(
                r"Software\regashii\wine-br[a]cket",
                Key::new().with(ValueName::Default, Value::Sz("test".to_string())),
            )
            .with(
                r"Software\regashii\wine-link",
                Key::new()
                    .with_wine_option(wine::KeyOption::Link)
                    .with("SymbolicLinkValue", Value::Sz("foo".to_string())),
            );

        assert_eq!(deserialized, registry);

        assert_eq!(
            r#"
WINE REGISTRY Version 2
#arch=win32

[Software\\regashii\\wine] 1729718050
#time=1db259080cb98c4
#class="foo"
@=""
"binary-a"=hex:61
"dword-1"=dword:00000001
"expand-sz-a"=str(2):"a"
"multi-sz-a-b"=str(7):"a\0b\0"
"sz-a"="a"
"sz-empty"=""
"sz-str"="x"

[Software\\regashii\\wine-br\[a\]cket]
@="test"

[Software\\regashii\\wine-link]
#link
"SymbolicLinkValue"="foo"

[Software\\regashii\\\x65e5\x672c\x8a9e]
"sz-\x3042"="\x3042"
"#
            .trim_start(),
            deserialized.serialize()
        );
    }

    #[test]
    fn apply() {
        let mut base = Registry::new(Format::Regedit5)
            .with(
                r"HKEY_CURRENT_USER\Software\regashii\updated",
                Key::new()
                    .with(ValueName::Default, Value::Sz("untouched".to_string()))
                    .with("changed", Value::Dword(1))
                    .with("deleted", Value::Binary(vec![1])),
            )
            .with(
                r"HKEY_CURRENT_USER\Software\regashii\replaced",
                Key::new().with("old", Value::Qword(1)),
            )
            .with(
                r"HKEY_CURRENT_USER\Software\regashii\untouched",
                Key::new().with("untouched", Value::Dword(0)),
            )
            .with(r"HKEY_CURRENT_USER\Software\regashii\deleted", Key::new());

        let patch = Registry::new(Format::Regedit5)
            .with(
                r"HKEY_CURRENT_USER\Software\regashii\updated",
                Key::new()
                    .with("changed", Value::Dword(2))
                    .with("added", Value::Sz("foo".to_string()))
                    .with("deleted", Value::Delete),
            )
            .with(
                r"HKEY_CURRENT_USER\Software\regashii\replaced",
                Key::replaced().with("new", Value::Qword(2)),
            )
            .with(r"HKEY_CURRENT_USER\Software\regashii\deleted", Key::deleted());

        base.apply(patch);

        assert_eq!(
            r#"
Windows Registry Editor Version 5.00

[HKEY_CURRENT_USER\Software\regashii\replaced]
"new"=hex(b):02,00,00,00,00,00,00,00

[HKEY_CURRENT_USER\Software\regashii\untouched]
"untouched"=dword:00000000

[HKEY_CURRENT_USER\Software\regashii\updated]
@="untouched"
"added"="foo"
"changed"=dword:00000002
"#
            .trim_start(),
            base.serialize()
        );
    }

    #[test]
    fn wine_v2_escape_round_trip() {
        let original = Registry::new(Format::Wine2).with(
            "Software\\caféabc\\x1234\\a\tb",
            Key::new()
                .with(r"C:\x1234", Value::Sz(r"C:\x1234".to_string()))
                .with("unicode", Value::Sz("caféabc🌎".to_string()))
                .with(
                    "controls",
                    Value::Sz("\x01\x07\x08\t\n\x0b\x0c\r\x1b\x1f\x7f".to_string()),
                ),
        );

        let serialized = original.serialize();
        assert_eq!(
            r#"
WINE REGISTRY Version 2

[Software\\caf\x00e9abc\\x1234\\a\tb]
"C:\\x1234"="C:\\x1234"
"controls"="\x0001\a\b\t\n\v\f\r\e\x001f\x007f"
"unicode"="caf\x00e9abc\xd83c\xdf0e"
"#
            .trim_start(),
            serialized
        );

        let reparsed = Registry::deserialize(&serialized).unwrap();
        assert_eq!(original, reparsed);
    }

    #[test]
    fn wine_v2_hex_strings_utf16le() {
        let input = "\
WINE REGISTRY Version 2

[Software\\\\regashii]
\"sz\"=hex(1):61,00,62,00,00,00
\"sz-unterminated\"=hex(1):61,00,62,00
\"sz-unicode\"=hex(1):42,30,00,00
\"sz-invalid\"=hex(1):61,00,62
\"expand\"=hex(2):61,00,62,00,00,00
\"multi\"=hex(7):61,00,62,00,00,00,63,00,00,00,00,00
";
        let expected = Registry::new(Format::Wine2).with(
            r"Software\regashii",
            Key::new()
                .with("sz", Value::Sz("ab".to_string()))
                .with("sz-unterminated", Value::Sz("ab".to_string()))
                .with("sz-unicode", Value::Sz("あ".to_string()))
                .with(
                    "sz-invalid",
                    Value::Hex {
                        kind: Kind::Sz,
                        bytes: vec![0x61, 0x00, 0x62],
                    },
                )
                .with("expand", Value::ExpandSz("ab".to_string()))
                .with("multi", Value::MultiSz(vec!["ab".to_string(), "c".to_string()])),
        );

        assert_eq!(expected, Registry::deserialize(input).unwrap());
    }

    #[test]
    fn wine_v2_multi_sz() {
        let input = "\
WINE REGISTRY Version 2

[Software\\\\regashii]
\"empty\"=str(7):\"\"
\"single\"=str(7):\"a\\0\"
\"pair\"=str(7):\"a\\0b\\0\"
\"pair-no-trailing-nul\"=str(7):\"a\\0b\"
";
        let deserialized = Registry::deserialize(input).unwrap();
        let expected = Registry::new(Format::Wine2).with(
            r"Software\regashii",
            Key::new()
                .with("empty", Value::MultiSz(vec![]))
                .with("single", Value::MultiSz(vec!["a".to_string()]))
                .with("pair", Value::MultiSz(vec!["a".to_string(), "b".to_string()]))
                .with(
                    "pair-no-trailing-nul",
                    Value::MultiSz(vec!["a".to_string(), "b".to_string()]),
                ),
        );
        assert_eq!(expected, deserialized);

        let serialized = Registry::new(Format::Wine2)
            .with(
                r"Software\regashii",
                Key::new()
                    .with("empty", Value::MultiSz(vec![]))
                    .with("only-empty", Value::MultiSz(vec!["".to_string()]))
                    .with("single", Value::MultiSz(vec!["a".to_string()]))
                    .with(
                        "pair",
                        Value::MultiSz(vec!["a".to_string(), "".to_string(), "b".to_string()]),
                    ),
            )
            .serialize();
        assert_eq!(
            r#"
WINE REGISTRY Version 2

[Software\\regashii]
"empty"=str(7):""
"only-empty"=str(7):""
"pair"=str(7):"a\0b\0"
"single"=str(7):"a\0"
"#
            .trim_start(),
            serialized
        );
    }

    #[test]
    fn remove_clears_lowercase_name_cache() {
        let mut reg = Registry::new(Format::Regedit5).with(
            r"HKEY_CURRENT_USER\Software\Foo",
            Key::new().with("Bar", Value::Dword(1)),
        );

        reg.remove(&KeyName::new(r"HKEY_CURRENT_USER\Software\FOO"));
        assert!(reg.keys().is_empty());
        assert_eq!(
            KeyName::new(r"HKEY_CURRENT_USER\Software\foo"),
            reg.key_name(&KeyName::new(r"HKEY_CURRENT_USER\Software\foo"))
        );

        reg.insert(KeyName::new(r"HKEY_CURRENT_USER\Software\foo"), Key::new());
        assert!(
            reg.keys()
                .contains_key(&KeyName::new(r"HKEY_CURRENT_USER\Software\foo"))
        );

        let mut key = Key::new().with("Bar", Value::Dword(1));
        key.remove(&ValueName::named("BAR"));
        assert!(key.values().is_empty());
        assert_eq!(ValueName::named("bar"), key.value_name(&ValueName::named("bar")));

        key.insert(ValueName::named("bar"), Value::Dword(2));
        assert_eq!(Some(&Value::Dword(2)), key.values().get(&ValueName::named("bar")));
    }

    #[test]
    fn insert_merges_values_case_insensitively_and_preserves_addendum() {
        let input = "\
Windows Registry Editor Version 5.00

[HKEY_CURRENT_USER\\Software\\Foo] 12345
\"Bar\"=\"1\"
\"Keep\"=\"a\"

[HKEY_CURRENT_USER\\Software\\foo]
\"bar\"=\"2\"
";
        let deserialized = Registry::deserialize(input).unwrap();
        let expected = Registry::new(Format::Regedit5).with(
            r"HKEY_CURRENT_USER\Software\Foo",
            Key::new()
                .with_addendum("12345".to_string())
                .with("Bar", Value::Sz("2".to_string()))
                .with("Keep", Value::Sz("a".to_string())),
        );
        assert_eq!(expected, deserialized);

        // Replacing a key with different casing via apply() uses the new casing.
        let mut base = Registry::new(Format::Regedit5).with(
            r"HKEY_CURRENT_USER\Software\Foo",
            Key::new().with("Old", Value::Dword(1)),
        );
        let patch = Registry::new(Format::Regedit5).with(
            r"HKEY_CURRENT_USER\Software\foo",
            Key::replaced().with("New", Value::Dword(2)),
        );
        base.apply(patch);
        assert_eq!(
            Registry::new(Format::Regedit5).with(
                r"HKEY_CURRENT_USER\Software\foo",
                Key::new().with("New", Value::Dword(2)),
            ),
            base
        );
    }

    #[test]
    fn dword_big_endian() {
        let input = "\
Windows Registry Editor Version 5.00

[HKEY_CURRENT_USER\\Software\\regashii]
\"valid\"=hex(5):00,00,00,01
\"short\"=hex(5):01
\"long\"=hex(5):00,00,00,01,02
";
        let expected = Registry::new(Format::Regedit5).with(
            r"HKEY_CURRENT_USER\Software\regashii",
            Key::new()
                .with("valid", Value::DwordBigEndian(1))
                .with(
                    "short",
                    Value::Hex {
                        kind: Kind::DwordBigEndian,
                        bytes: vec![0x01],
                    },
                )
                .with(
                    "long",
                    Value::Hex {
                        kind: Kind::DwordBigEndian,
                        bytes: vec![0x00, 0x00, 0x00, 0x01, 0x02],
                    },
                ),
        );

        let deserialized = Registry::deserialize(input).unwrap();
        assert_eq!(expected, deserialized);
        assert_eq!(
            r#"
Windows Registry Editor Version 5.00

[HKEY_CURRENT_USER\Software\regashii]
"long"=hex(5):00,00,00,01,02
"short"=hex(5):01
"valid"=hex(5):00,00,00,01
"#
            .trim_start(),
            deserialized.serialize()
        );
    }

    #[test]
    fn wine_v2_multiple_global_options() {
        let registry = Registry::new(Format::Wine2)
            .with_wine_option(wine::GlobalOption::Arch("win64".to_string()))
            .with_wine_option(wine::GlobalOption::Other("foo=bar".to_string()))
            .with(r"Software\regashii", Key::new());

        let serialized = registry.serialize();
        assert_eq!(
            r#"
WINE REGISTRY Version 2
#arch=win64
#foo=bar

[Software\\regashii]
"#
            .trim_start(),
            serialized
        );
        assert_eq!(registry, Registry::deserialize(&serialized).unwrap());
    }

    #[test]
    fn apply_merges_wine_options_by_variant() {
        let mut base = Registry::new(Format::Wine2)
            .with_wine_option(wine::GlobalOption::Arch("win64".to_string()))
            .with_wine_option(wine::GlobalOption::Other("base=1".to_string()))
            .with(
                r"Software\regashii",
                Key::new()
                    .with_wine_option(wine::KeyOption::Time("111".to_string()))
                    .with_wine_option(wine::KeyOption::Class("MyClass".to_string()))
                    .with_wine_option(wine::KeyOption::Link)
                    .with_wine_option(wine::KeyOption::Other("kbase=1".to_string())),
            );

        let patch = Registry::new(Format::Wine2)
            .with_wine_option(wine::GlobalOption::Other("patch=2".to_string()))
            .with(
                r"Software\regashii",
                Key::new()
                    .with_wine_option(wine::KeyOption::Time("222".to_string()))
                    .with_wine_option(wine::KeyOption::Other("kpatch=2".to_string())),
            );

        base.apply(patch);

        assert_eq!(
            Registry::new(Format::Wine2)
                .with_wine_option(wine::GlobalOption::Arch("win64".to_string()))
                .with_wine_option(wine::GlobalOption::Other("base=1".to_string()))
                .with_wine_option(wine::GlobalOption::Other("patch=2".to_string()))
                .with(
                    r"Software\regashii",
                    Key::new()
                        .with_wine_option(wine::KeyOption::Time("222".to_string()))
                        .with_wine_option(wine::KeyOption::Class("MyClass".to_string()))
                        .with_wine_option(wine::KeyOption::Link)
                        .with_wine_option(wine::KeyOption::Other("kbase=1".to_string()))
                        .with_wine_option(wine::KeyOption::Other("kpatch=2".to_string())),
                ),
            base
        );

        // Patching Arch and Class replaces only those variants.
        let arch_patch = Registry::new(Format::Wine2)
            .with_wine_option(wine::GlobalOption::Arch("win32".to_string()))
            .with(
                r"Software\regashii",
                Key::new().with_wine_option(wine::KeyOption::Class("NewClass".to_string())),
            );
        base.apply(arch_patch);

        assert_eq!(
            Registry::new(Format::Wine2)
                .with_wine_option(wine::GlobalOption::Arch("win32".to_string()))
                .with_wine_option(wine::GlobalOption::Other("base=1".to_string()))
                .with_wine_option(wine::GlobalOption::Other("patch=2".to_string()))
                .with(
                    r"Software\regashii",
                    Key::new()
                        .with_wine_option(wine::KeyOption::Time("222".to_string()))
                        .with_wine_option(wine::KeyOption::Class("NewClass".to_string()))
                        .with_wine_option(wine::KeyOption::Link)
                        .with_wine_option(wine::KeyOption::Other("kbase=1".to_string()))
                        .with_wine_option(wine::KeyOption::Other("kpatch=2".to_string())),
                ),
            base
        );
    }

    #[test]
    fn get_case_insensitive() {
        let mut reg = Registry::new(Format::Regedit5).with(
            r"HKEY_CURRENT_USER\Software\Foo",
            Key::new()
                .with(ValueName::Default, Value::Sz("def".to_string()))
                .with("Bar", Value::Dword(42)),
        );

        let key = reg.get(&KeyName::new(r"hkey_current_user\software\foo\")).unwrap();
        assert_eq!(Some(&Value::Sz("def".to_string())), key.get(&ValueName::Default));
        assert_eq!(Some(&Value::Dword(42)), key.get(&ValueName::named("Bar")));
        assert_eq!(Some(&Value::Dword(42)), key.get(&ValueName::named("bAr")));
        assert_eq!(None, key.get(&ValueName::named("missing")));

        assert_eq!(None, reg.get(&KeyName::new(r"HKEY_CURRENT_USER\Software\Missing")));

        reg.remove(&KeyName::new(r"hkey_current_user\software\foo"));
        assert_eq!(None, reg.get(&KeyName::new(r"HKEY_CURRENT_USER\Software\Foo")));
    }

    #[test]
    fn wine_v2_duplicate_arch() {
        let input = "\
WINE REGISTRY Version 2
#arch=win32
#arch=win64
";
        let expected = Registry::new(Format::Wine2).with_wine_option(wine::GlobalOption::Arch("win64".to_string()));

        assert_eq!(expected, Registry::deserialize(input).unwrap());
    }

    #[test]
    fn wine_v2_non_string_str_kind() {
        let input = "\
WINE REGISTRY Version 2

[Software\\\\regashii]
\"link\"=str(6):\"foo\"
\"none\"=str(0):\"a\"
";
        let expected = Registry::new(Format::Wine2).with(
            r"Software\regashii",
            Key::new()
                .with(
                    "link",
                    Value::Hex {
                        kind: Kind::Link,
                        bytes: vec![0x66, 0x00, 0x6f, 0x00, 0x6f, 0x00, 0x00, 0x00],
                    },
                )
                .with(
                    "none",
                    Value::Hex {
                        kind: Kind::None,
                        bytes: vec![0x61, 0x00, 0x00, 0x00],
                    },
                ),
        );

        assert_eq!(expected, Registry::deserialize(input).unwrap());
    }

    #[test]
    fn insert_replace_discards_previous_key_contents() {
        let mut reg = Registry::new(Format::Wine2).with(
            r"Software\Foo",
            Key::new()
                .with_addendum("111".to_string())
                .with_wine_option(wine::KeyOption::Link)
                .with("old", Value::Dword(1)),
        );

        reg.insert(
            KeyName::new(r"Software\foo"),
            Key::replaced().with("new", Value::Dword(2)),
        );

        // Inserting a Replace key is equivalent to Delete followed by Add:
        // old values, options, addendum, and key casing are replaced.
        let expected_after_replace =
            Registry::new(Format::Wine2).with(r"Software\foo", Key::replaced().with("new", Value::Dword(2)));
        assert_eq!(expected_after_replace, reg);

        // A subsequent Add still merges into the Replace key and keeps its casing.
        reg.insert(KeyName::new(r"Software\FOO"), Key::new().with("extra", Value::Dword(3)));
        assert_eq!(
            Registry::new(Format::Wine2).with(
                r"Software\foo",
                Key::replaced()
                    .with("new", Value::Dword(2))
                    .with("extra", Value::Dword(3)),
            ),
            reg
        );
    }

    #[test]
    fn deleted_key_ignores_values_and_options() {
        let input = "\
WINE REGISTRY Version 2

[-Software\\\\Foo]
#link
\"ignored\"=\"1\"
";
        let deserialized = Registry::deserialize(input).unwrap();
        assert_eq!(
            Registry::new(Format::Wine2).with(r"Software\Foo", Key::deleted()),
            deserialized
        );
    }
}
