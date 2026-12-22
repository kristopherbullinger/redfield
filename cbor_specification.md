# Redfield CBOR Mapping Specification

This document specifies how redfield schema types map to CBOR (RFC 8949).
Redfield defines two CBOR encodings of the same schema'd value. Both use the
media type `application/cbor`; they differ only in how messages and oneofs
are laid out.

| Encoding name | Layout | Messages encode as | Needs schema to interpret? |
|---|---|---|---|
| `cbor` | map | CBOR map keyed by **field name** | No — names are on the wire |
| `cbor-positional` | positional | CBOR array indexed by **field number** | Yes |

`cbor` is "binary JSON": the same structure and keys as the JSON encoding
(`json_mapping_specification.md`), with CBOR's native types for integers,
floats, and bytes. `cbor-positional` is the compact encoding; it relies on
field numbers being exactly `0..N-1` (see `schema_specification.md`).

Both encodings share every rule below except the encoding of messages and
oneofs, which differs per layout. How encodings are selected over
HTTP is specified in `http_specification.md`.

## Layout detection

- Every payload is a message, so the top-level CBOR item is a **map** (`cbor`)
  or an **array** (`cbor-positional`). Decoders determine the layout from
  the top-level item's major type; no out-of-band signal is needed.
- **One layout per payload.** Every message and oneof anywhere in the
  payload MUST use the layout of the top-level item. A message or oneof in
  the other layout is a decode error.
- `List` and `Map<K, V>` values are data, not message structure: they are
  always CBOR arrays and maps respectively, in both layouts.

## General rules

- A payload is exactly **one CBOR data item**. Trailing bytes after the item
  are a decode error.
- Encoders MUST NOT emit CBOR tags. Decoders MUST accept the self-described
  CBOR tag (55799) wrapping the top-level item and ignore it; any other tag
  is a decode error.
- Encoders MUST use definite-length arrays, maps, and strings. Decoders
  SHOULD accept indefinite-length items.
- **Deterministic encoding**: encoders SHOULD produce RFC 8949 §4.2.1 "core
  deterministic encoding" — shortest-form integers, lengths, and floats,
  definite lengths, and map keys sorted by the bytewise order of their
  encoded form. (Note: for text keys this sorts shorter keys first, which
  differs from the JSON canonical form's key order.)
- **Presence**: an `Option<T>` field that is `None` is omitted (map layout)
  or encoded as CBOR `null` (positional layout; see below). Decoders treat
  an explicit CBOR `null` as `None` in both layouts. A missing required
  field, or a `null` for a non-`Option`, non-`null`-typed field, is a decode
  error.

## Scalar type mappings (both layouts)

| Redfield type | CBOR representation |
|---|---|
| `bool` | `true` / `false` (simple values 21 / 20) |
| `u8` … `u64`, `i8` … `i64` | CBOR integer (major type 0 or 1) |
| `f32`, `f64` | CBOR float |
| `string` | text string (major type 3), valid UTF-8 |
| `bytes` | byte string (major type 2) |
| `null` | `null` (simple value 22) |
| `List<T>` | array of `T` |
| `List<T, N>` | array of exactly `N` `T` values; fewer or more is a decode error |
| `Map<K, V>` | CBOR map with native keys (see Maps) |
| `Option<T>` | the `T` value, or absent / `null` (see Presence) |
| `enum` | CBOR unsigned integer: the variant's value (see Enums) |
| `message` | per layout (see Messages) |
| `oneof` | per layout (see Oneofs) |

- **Integers**: all widths, including 64-bit, are native CBOR integers — no
  string form. Decoders MUST reject values outside the range of the
  schema's integer type.
- **Floats**: encoders emit the shortest float width that preserves the value
  exactly (half, single, or double), per deterministic encoding. `NaN`,
  `Infinity`, and `-Infinity` are native CBOR floats. Decoders MUST accept
  any float width, and MUST also accept a CBOR integer for a float field.
- **Option inside containers**: `List<Option<T>>` and `Map<K, Option<V>>`
  encode `None` elements as CBOR `null`.

## Maps

- `Map<K, V>` encodes as a CBOR map. Keys use their native CBOR type, not a
  stringified form: `string` → text string, integer types → CBOR integer,
  `bool` → `true`/`false`.
- A key whose CBOR type does not match `K` (or is out of range for an
  integer `K`) is a decode error.

## Messages

### Map layout (`cbor`)

- A message is a CBOR map whose keys are **field names** as text strings
  and whose values are the field values.
- `None` `Option` fields MUST be omitted by encoders.
- Unknown keys are ignored (same as JSON).
- **Reserved fields** (see `schema_specification.md`): encoders never emit
  them; decoders ignore a key with a reserved field's name.

### Positional layout (`cbor-positional`)

- A message is a CBOR array. Element `i` holds the value of the field whose
  field number is `i`.
- An `Option` field that is `None` is encoded as `null` in its slot.
- **Reserved fields**: encoders write `null` in the slot; decoders ignore the
  slot's contents, whatever they are.
- **Trailing truncation**: encoders MUST omit trailing elements that are
  `None` `Option` fields or reserved fields, so the array ends at the last
  present field. (A `null`-typed field is present — its value is `null` —
  and is not truncated.) An empty message, or one whose fields are all
  `None` or reserved, encodes as an empty array.
- Decoders treat a missing trailing element as an absent field: `None` for
  an `Option` field, nothing for a reserved field, a decode error for any
  other field.
- **Forward compatibility**: decoders MUST ignore elements beyond the last
  field number they know (written by a newer schema).

## Oneofs

### Map layout (`cbor`)

- A oneof is a CBOR map with **exactly one** entry, whose key is the variant
  name (text string) and whose value is the variant's value.
- An empty map, a map with more than one entry, or an unknown or reserved
  variant name is a decode error.

### Positional layout (`cbor-positional`)

- A oneof is a 2-element CBOR array `[variant_number, value]`.
- An array of any other length, or an unknown or reserved variant number, is
  a decode error.

## Enums

- In both layouts, enums encode as the variant's **integer value**, never
  its name (same as JSON). Any other CBOR type is a decode error.
- If the enum declares `UNKNOWN`, an unrecognized value is preserved and
  re-encoded as the same integer. If it does not, an unrecognized value is a
  decode error.

## Example

Schema (from the README):

```
message PointConditions {
  precip_type@0: Option<PrecipType>,
  units@1: Units,
  temperature@2: i16,
  is_night@3: bool,
  uv_index@4: i16,
}
```

Value: `precip_type = None, units = Imperial (1), temperature = 72,
is_night = false, uv_index = 3`.

`cbor` (CBOR diagnostic notation; deterministic key order):

```
{"units": 1, "is_night": false, "uv_index": 3, "temperature": 72}
```

`cbor-positional`:

```
[null, 1, 72, false, 3]
```

## Relationship to JSON

`cbor` and JSON share field names and structure, so a generic
(schema-unaware) CBOR↔JSON converter preserves the *shape* of a payload —
useful for logging and debugging. It does not reliably produce a decodable
payload in the other encoding, because scalar representations differ
(64-bit integers, `bytes`, float specials, and non-string `Map` keys).
Enums are integers in every encoding.
Exact transcoding between any two redfield encodings requires the schema.
