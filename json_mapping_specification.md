# Redfield JSON Mapping Specification

This document specifies how redfield schema types map to JSON. JSON is the
sole encoding format for redfield services; this spec is the wire contract.

## General rules

- Message fields are encoded as JSON object members keyed by **field name**
  (the identifier from the schema). Field names are restricted to
  `[a-zA-Z_][a-zA-Z0-9_]*`, so they are always valid JSON keys.
- **Canonical ordering**: encoders SHOULD emit object members sorted
  lexicographically by key, recursively at every level (this produces
  deterministic output for caching, diffs, and tests — see
  `http_specification.md`). For `Map` values, entries are emitted sorted by
  key.
- **Duplicate keys are not allowed.** Encoders MUST NOT emit them; decoders
  MUST reject objects containing duplicate keys. (Implementations require a
  JSON parser that detects duplicates — most off-the-shelf parsers silently
  keep the last value, so this may need custom handling.)
- **Unknown members are ignored.** Decoders are NOT required to retain
  unrecognized fields; they may be dropped. (Forward compatibility is
  preserved at the schema level — a newer service simply has more fields.)
- **Presence**: a field whose type is `Option<T>` may be omitted from the
  object entirely; an explicit JSON `null` is also interpreted as absent
  (`None`). Fields of any other type MUST be present; a missing required
  field is a decode error. A JSON `null` value for a non-`Option`,
  non-`null`-typed field is a decode error.
- Integers are represented as JSON numbers, which are IEEE-754 doubles.
  Values must be exactly representable; this is why 64-bit integers are
  encoded as strings (below).

## Type mappings

| Redfield type | JSON representation |
|---|---|
| `bool` | `true` / `false` |
| `u8`, `i8`, `u16`, `i16`, `u32`, `i32` | JSON number |
| `u64`, `i64` | JSON **string** containing the decimal integer (e.g. `"9223372036854775807"`) |
| `f32`, `f64` | JSON number; the special values `NaN`, `Infinity`, `-Infinity` are encoded as the strings `"NaN"`, `"Infinity"`, `"-Infinity"` |
| `string` | JSON string (UTF-8) |
| `bytes` | base64url string per RFC 4648 section 5 (URL-safe alphabet, `=` padding) |
| `null` | JSON `null` |
| `enum` | JSON **string**: the variant name (see below) |
| `message` | JSON object |
| `oneof` | JSON object with exactly one member (see below) |
| `List<T>` | JSON array of `T` values |
| `Array<T, N>` | JSON array of exactly `N` `T` values; fewer or more is a decode error |
| `Map<K, V>` | JSON object; keys are strings (see below) |
| `Option<T>` | the `T` value, or absent/`null` (see Presence above) |

## Enums

- Known variants encode as their **name** as a JSON string:
  `"precip_type": "Rain"`.
- Decoders MUST also accept the variant's integer value as a JSON number —
  this permits forward compatibility (a client that knows a newer variant
  value but not yet its name) and hand-written payloads. Encoders MUST emit
  the string form.
- If the enum declares `UNKNOWN` and an unrecognized numeric value is
  received, it is preserved as that numeric value. If the enum does not
  declare `UNKNOWN`, an unrecognized value (string or number) is a decode
  error.

## Oneofs

- A oneof encodes as a JSON object with **exactly one** member, whose key is
  the variant name and whose value is the variant's type:
  `"location": { "zipcode": "90210" }`.
- An empty object or an object with more than one member is a decode error.
- `Option` may not appear in oneof variants (variant presence is the
  optionality), so a present variant always has a non-null value unless its
  type is itself `null`.

## Maps

- `Map<K, V>` encodes as a JSON object. Object keys are always strings.
- `K` is restricted to scalar types: `string`, integer types, or `bool`.
- Non-string keys are encoded as their canonical string form:
  - integers → decimal representation (same as JSON number formatting)
  - `bool` → `"true"` / `"false"`
  - `string` → the string itself
- Decoders parse keys back to `K` per the schema; a key that fails to parse
  as `K` is a decode error. Duplicate keys after stringification are a decode
  error (already covered by the general duplicate-key rule).

## Options and nulls

- `Option<T>`: `None` encodes as an absent member (canonical) — encoders
  MUST omit the key. Decoders treat both absent and explicit `null` as `None`.
- `Option` may not wrap `Option`, `null`, or appear in oneof variants.
- The `null` type encodes as JSON `null` and may only appear where a type is
  expected (typically as a oneof variant).

## Numbers and precision

- JSON numbers are doubles; all integer types except `u64`/`i64` fit in the
  safe integer range (±2^53) and encode as numbers.
- `u64`/`i64` encode as decimal strings to avoid precision loss. Decoders
  MUST accept both the string form and a JSON number (for convenience), but
  encoders MUST emit strings.
- `f32`/`f64` encode as the shortest round-trippable JSON number. Decoders
  accept any JSON number for float fields.

## Scope boundary

This spec covers payload encoding only — request/response bodies and any
structured values exchanged between client and service. How GET procedure
inputs are represented in URL query strings, content-type headers, and error
responses is specified by the HTTP binding spec (deferred; see
`design_notes.md`).
