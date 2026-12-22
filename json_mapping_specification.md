# Redfield JSON Mapping Specification

This document specifies how redfield schema types map to JSON. JSON is the
default encoding for redfield services and the only one browsers can parse
natively; the CBOR encodings are specified in `cbor_specification.md`.

## General rules

- Message fields are encoded as JSON object members keyed by **field name**
  (the identifier from the schema). Field names are restricted to
  `[a-zA-Z][a-zA-Z0-9_]*`, so they are always valid JSON keys.
- **Unknown members are ignored.** Decoders are NOT required to retain
  unrecognized fields; they may be dropped. (Forward compatibility is
  preserved at the schema level — a newer service simply has more fields.)
- **Reserved fields** (see `schema_specification.md`): encoders never emit
  them; decoders ignore a member with a reserved field's name.
- **Presence**: a field whose type is `Option<T>` may be omitted from the
  object entirely; an explicit JSON `null` is also interpreted as absent
  (`None`). Fields of any other type MUST be present; a missing required
  field is a decode error. A JSON `null` value for a non-`Option`,
  non-`null`-typed field is a decode error.
- Encoders SHOULD produce the **canonical form** (see below). Decoders accept
  any valid JSON.

## Type mappings

| Redfield type | JSON representation |
|---|---|
| `bool` | `true` / `false` |
| `u8`, `i8`, `u16`, `i16`, `u32`, `i32` | JSON number |
| `u64`, `i64` | JSON **string** containing the decimal integer (e.g. `"9223372036854775807"`) |
| `f32`, `f64` | JSON number; the special values `NaN`, `Infinity`, `-Infinity` are encoded as the strings `"NaN"`, `"Infinity"`, `"-Infinity"` |
| `string` | JSON string (UTF-8) |
| `bytes` | base64url string per RFC 4648 section 5 (URL-safe alphabet), **without** `=` padding; see below |
| `null` | JSON `null` |
| `enum` | JSON **number**: the variant's integer value (see below) |
| `message` | JSON object |
| `oneof` | JSON object with exactly one member (see below) |
| `List<T>` | JSON array of `T` values |
| `List<T, N>` | JSON array of exactly `N` `T` values; fewer or more is a decode error |
| `Map<K, V>` | JSON object; keys are strings (see below) |
| `Option<T>` | the `T` value, or absent/`null` (see Presence above) |

## Enums

- Enums encode as the variant's **integer value**, never its name:
  `"precip_type": 1`. Names exist only in the schema and generated code.
- Decoders accept only a JSON number; a string is a decode error.
- If the enum declares `UNKNOWN`, an unrecognized value is preserved and
  re-encoded as the same integer. If the enum does not declare `UNKNOWN`,
  an unrecognized value is a decode error.

## Bytes

- `bytes` values encode as base64url (RFC 4648 §5: `-` and `_` instead of
  `+` and `/`) **without padding**: `"-w"`, not `"-w=="`. Padding carries no
  information, and in URLs each `=` costs three bytes (`%3D`).
- Decoders MUST accept both unpadded and correctly padded input. Any other
  character, or a length that cannot result from base64url encoding, is a
  decode error.
- This matches the unpadded base64url used for CBOR GET inputs
  (`http_specification.md`) and the byte-string form produced by RFC 8949
  §6.1 CBOR→JSON conversion.

## Oneofs

- A oneof encodes as a JSON object with **exactly one** member, whose key is
  the variant name and whose value is the variant's type:
  `"location": { "zipcode": "90210" }`.
- An empty object, an object with more than one member, or a member whose
  key is not a variant name (including a reserved variant) is a decode
  error.
- `Option` may not appear in oneof variants (variant presence is the
  optionality), so a present variant always has a non-null value unless its
  type is itself `null`.

## Maps

- `Map<K, V>` encodes as a JSON object. Object keys are always strings.
- `K` is restricted to scalar types: `string`, integer types, or `bool`.
- Non-string keys are encoded as their canonical string form:
  - integers → decimal digits with no leading zeros (except `"0"`) and a
    leading `-` only for negative values; no `+`, exponent, or whitespace
  - `bool` → `"true"` / `"false"`
  - `string` → the string itself
- Decoders parse keys back to `K` per the schema; a key that fails to parse
  as `K` is a decode error.

## Options and nulls

- `Option<T>`: `None` encodes as an absent member (canonical) — encoders
  MUST omit the key. Decoders treat both absent and explicit `null` as `None`.
- `Option` may not wrap `Option`, `null`, or appear in oneof variants.
- The `null` type encodes as JSON `null` and may only appear where a type is
  expected (typically as a oneof variant).

## Numbers

- Integers other than `u64`/`i64`, and all floats, are JSON numbers.
- `u64`/`i64` encode as decimal strings, since JSON numbers are IEEE-754
  doubles and cannot represent every 64-bit integer. The string uses the
  same canonical integer form as integer `Map` keys (above). Decoders MUST
  accept both the string form and a JSON number, but encoders MUST emit
  strings.
- **Range checking.** Decoders MUST check values against the field's type:
  - Integer fields (in number or string form, and integer `Map` keys)
    require an integral value within the type's range; anything else is a
    decode error. Integrality is numeric, so `1.0` and `1e2` are accepted
    for an integer field.
  - `f32` fields round to the nearest `f32`; a finite value whose magnitude
    exceeds the largest finite `f32` is a decode error. `f64` fields accept
    any JSON number.

## Canonical form

The canonical JSON encoding of a value is its **RFC 8785 (JSON
Canonicalization Scheme, JCS)** serialization. In summary:

- No insignificant whitespace.
- Object members are sorted by key, comparing keys as sequences of UTF-16
  code units. Field names are ASCII, so for messages this is plain ASCII
  order; it only matters for `Map<string, V>` keys containing non-ASCII
  characters.
- Strings escape only `"`, `\`, and the control characters U+0000–U+001F
  (as `\b`, `\t`, `\n`, `\f`, `\r`, or otherwise `\u00xx` in lowercase
  hex). All other characters, including non-ASCII, are written literally
  as UTF-8.
- Numbers are written with the ECMAScript number-to-string algorithm
  (RFC 8785 §3.2.2.3), applied to the value as an IEEE-754 double: `300`,
  not `300.0` or `3e2`; `0.5`; `1e+21`.
- **`f32` values** are first converted exactly to `f64` and then written as
  above, so the `f32` value nearest to 1.1 is written `1.100000023841858`.
  This keeps the rule implementable with every language's native double
  formatting (e.g. `Math.fround` in JavaScript).
- Values JCS cannot represent (`NaN`, `±Infinity`, 64-bit integers) are
  already strings in this mapping, so every redfield value has a canonical
  form.

Canonical form gives deterministic bytes for caching, diffs, and tests, and
in particular deterministic GET URLs (see `http_specification.md`).

## Scope boundary

This spec covers payload encoding only — request/response bodies and any
structured values exchanged between client and service. How GET procedure
inputs are represented in URL query strings, content-type headers, encoding
negotiation, and error responses is specified in `http_specification.md`.
