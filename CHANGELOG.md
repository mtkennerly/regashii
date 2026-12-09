## v0.5.0 (2026-12-09)

* Added:
  * `Registry::get` and `Key::get` for case-insensitive lookups.
* Fixed:
  * Unrecognized Wine global/key options (e.g., `#foo`) and empty `#class=""` directives
    no longer swallow the rest of the file or halt parsing during deserialization.
  * Wine string/key escaping and unescaping:
    * Zero-pad `\x` escapes to 4 hex digits on serialize and accept 1–4 hex digits on deserialize.
    * Decode Wine escapes in a single pass so literal sequences like `\\x1234` are not double-unescaped.
    * Support Wine C escapes (`\a`, `\b`, `\e`, `\f`, `\t`, `\v`) and control characters (`< 0x20`, `0x7f`)
      on both serialize and deserialize.
  * `Format::Wine2` now decodes `hex(1)`, `hex(2)`, and `hex(7)` values as UTF-16LE
    instead of ASCII/UTF-8.
  * `Format::Wine2` `MultiSz` (`str(7):`) values now filter empty entries on deserialize
    and include the trailing `\0` terminator on serialize for non-empty lists.
  * Hex values now allow a `\` line continuation immediately after `hex:` or `hex(X):`.
  * `Registry::remove` and `Key::remove` now remove the lowercase lookup cache entry
    when the removed name contains uppercase characters.
  * `Registry::insert` now merges values case-insensitively across repeated key sections
    and preserves an existing addendum when the later section omits one.
  * `hex(5):` (`Kind::DwordBigEndian`) values now deserialize as `Value::DwordBigEndian`
    instead of `Value::Dword` and fall back to `Value::Hex` instead of panicking or truncating
    when the byte length is not 4.
  * Multiple Wine global options now serialize on separate lines instead of being concatenated
    onto a single line.
  * `Registry::apply`, `Key::apply`, `Registry::insert`, and `insert_wine_option` now merge
    Wine options by variant (replacing conflicting `Arch`, `Time`, or `Class` options while
    preserving other options) instead of overwriting the entire option set or keeping duplicates.
  * Wine key headers now terminate at the first unescaped `]` (matching Wine's parser)
    so trailing comments containing `]` do not get absorbed into the key name.
  * Empty-quoted value names (`""=...`) now parse as `ValueName::Default` in both
    Regedit and Wine formats.
  * Unparsable lines (such as malformed value lines starting with `"` or `@`, or `#` lines
    in non-Wine formats) are now skipped instead of silently truncating the rest of the file.
  * Fixed BOM stripping and encoding detection for UTF-8-with-BOM and UTF-16BE-with-BOM files.
  * Header-only registry files without a trailing newline now deserialize instead of returning `UnknownFormat`.
  * `dword:` values with 1–7 hex digits (unpadded) are now accepted during deserialization.
  * `Registry::deserialize` now deduplicates Wine `#arch=` global options via `insert_wine_option`.
  * `str(X):` values with non-string types now fall back to `Value::Hex` (UTF-16LE bytes)
    instead of `Value::Delete`.
  * `Registry::insert` with `KeyKind::Replace` now discards the previous key's values,
    Wine options, addendum, and casing (matching `Delete` followed by `Add` and `Registry::apply`).
  * Deleted keys (`KeyKind::Delete`) now ignore attached values and Wine key options
    during both serialization and deserialization.
  * Wine `#class="..."` key options now use Wine string escaping on serialize and deserialize.

## v0.4.0 (2025-03-28)

* Added:
  * `Registry::with_many`, `Key::with_many`, `ValueName::raw`.
    ([Contributed by cyberphantom52](https://github.com/mtkennerly/regashii/pull/5))

## v0.3.0 (2025-03-26)

* Added:
  * `Registry::apply`, `Registry::remove`, `Registry::remove_wine_option`, `Key::remove`, `Key::remove_wine_option`.
* Fixed:
  * Wine global options were serialized (if set) even in non-Wine formats.
    This issue did not occur with key options.

## v0.2.0 (2024-10-27)

* Added:
  * Support for the `WINE REGISTRY Version 2` format.
    This includes Wine's global options (e.g., `#arch=win32`),
    key-level options (e.g., `#link`),
    and string values written as `"name"=str:"data"`.
  * Support for addenda after key names (e.g., `[foo] 123`).
    Regedit ignores this, but Wine uses it to store the modified time.
  * `error::Deserialize::Unparsable`, `Registry::format`, `Format::raw`, and `KeyName::raw`,
* Fixed:
  * Extra backslashes in key paths are now ignored and normalized.
  * Quotes and semicolons in key names no longer corrupt the deserialization.
  * Empty string values are now preserved when deserializing.
  * Parsing performance would degrade as the size of the input increased.
    On each key/value insert,
    the library would iterate through all keys/values found so far
    to check for a potential case-insensitive match.
    Now, the library caches the case-normalized form on insert,
    so that later lookups are O(1).
* Changed:
  * Parsing is now much faster due to moving away from regular expressions.
    In release mode, the library can parse a 520 MB full registry export in 5 seconds,
    which would have taken 20 seconds previously
    (even with the key lookup fix mentioned above).
  * `Key` is now a struct instead of an enum.
  * Values serialized as hexadecimal bytes (e.g., `Kind::Binary`)
    are now split onto multiple lines when they're long enough.
  * Renamed `Registry::update` to `Registry::insert`,
    `Key::update` to `Key::insert`,
    and added underscores to the `Format` string constants.
* Removed:
  * `Registry::keys_mut` because it would interfere with the case-normalized lookup optimizations.
  * Dependency on `once_cell`, using `std::sync::LazyLock` instead.

## v0.1.0 (2024-05-29)

* Initial release.
