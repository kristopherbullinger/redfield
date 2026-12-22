# Redfield File

A redfield document is a single, self-contained file describing one or more
services and all of the types they use. (Imports between documents are
deferred; see `design_notes.md`.)

### EBNF
This file documents the structure of a redfield schema file using EBNF syntax. 
|Syntax Item|Meaning|
|-----------|-------|
|`X \| Y`   | either X or Y|
|`(X Y)`    |"X then Y" counts as a single item|
|`[ X ]`    |option: X zero or one time|
|`{ X }`    |repetition: X zero or more times|

```
document = { top_level_definition }
top_level_definition = message | service | enum | oneof
base_type = "u8" | "i8" | "u16" | "i16" | "u32" | "i32" | "u64" | "i64" | "f32" | "f64" | "bool" | "string" | "bytes" | "null"

ascii_alphanumeric = ascii_digit | ascii_alpha
ascii_alpha = ascii_alpha_upper | ascii_alpha_lower
ascii_alpha_lower = "a"..."z"
ascii_alpha_upper = "A"..."Z"
ascii_digit = "0"..."9"

one_or_more_digits = ascii_digit { ascii_digit }
decimal_number = one_or_more_digits
hex_digit = ascii_digit | "A"..."F" | "a"..."f"
hex_number = "0x" hex_digit { hex_digit }
binary_digit = "0" | "1"
binary_number = "0b" binary_digit { binary_digit }

ident = ascii_alpha { ascii_alphanumeric | "_" }
string_literal = '"' { string_char | escape } '"'
string_char = any character except '"', '\', or a newline
escape = '\' ( '"' | '\' | '/' | 'n' | 'r' | 't' )

type = container_type | base_type | ident
container_type = "List" "<" type [ "," decimal_number ] ">"
                | "Map" "<" type "," type ">"
                | "Option" "<" type ">"

// `List<T>` is an unsized list, `List<T, N>` a fixed-size list of N items,
// `Map<K, V>` an associative array, and `Option<T>` an optional (nullable)
// value. `Map`'s key type K is restricted to scalar types (string, integer,
// or bool). The `Name<Args>` form is chosen so that user-defined generics
// (`Foo<Bar>`) can be added later without a syntax migration; `List` and
// `Map` are expected to remain builtins since they require value-level
// parameters / have target-language constraints.
//
// Option rules: `Option<Option<T>>` is invalid; `Option` may not appear in
// oneof variants (variant presence is already optional); `Option<null>` is
// invalid. `Option` inside List/Map values is permitted (JSON null
// elements) unless a target language objects.

message = "message" ident message_body
message_body = "{" { enum | oneof | message | message_field | reserved_field } "}"
message_field = [ "deprecated" ] ident "@" field_number ":" type ","
reserved_field = "reserved" ident "@" field_number ","
field_number = "0" | ("1"..."9" { ascii_digit })

enum = "enum" ident enum_body
enum_body = "{" { [ "deprecated" ] ident "=" enum_variant_value ","} [ "UNKNOWN" "," ] "}"
enum_variant_value = decimal_number | hex_number | binary_number

oneof = "oneof" ident oneof_body
oneof_body = "{" { enum | oneof | message | oneof_field | reserved_field } "}"
oneof_field = [ "deprecated" ] ident "@" field_number ":" type ","

service = "service" ident "{" [ "base_url" "=" string_literal ";" ] { procedure } "}"
procedure = [ "deprecated" ] verb ident "(" [ ident ] ")" [ "->" ident ] ";"
verb = "GET" | "POST"
```

## Names and scopes

- **Scopes.** The document's top level is the outermost scope. Each
  `message` and `oneof` body is a scope nested inside the scope where that
  message or oneof is defined. (Enums contain no type definitions and are
  not scopes.)
- **Visibility.** A type name used in a field or variant is resolved by
  looking in the scope of the enclosing message or oneof, then in each
  enclosing scope outward to the top level. A type is therefore visible to
  everything defined in the same scope or in a scope nested inside it.
  Types nested in *other* messages or oneofs are not visible, and there is
  no qualified-name syntax for reaching them.
- **Order does not matter.** A type may be referenced before it is
  defined, and types may refer to themselves or to each other recursively.
- **Uniqueness.**
  - Type names are unique within a scope, and a nested type may not reuse
    the name of a type in any enclosing scope (no shadowing).
  - Service names are unique within the document.
  - Field and variant names are unique within their message or oneof.
  - Enum variant names and values are unique within their enum.

```
message GetCurrentWeather {
  oneof Location {             // visible inside GetCurrentWeather
    zipcode@0: string,
    city@1: City,              // City is top-level: visible everywhere
  }
  location@0: Location,
}

message City {
  name@0: string,
  // loc@1: Location,          // error: Location is nested in another message
}
```

### Keywords as names

Keywords (`message`, `oneof`, `enum`, `service`, `reserved`, `deprecated`,
`GET`, `POST`, `base_url`, ...) may be used as field, variant, enum
variant, procedure, and service names; the parser tells them apart by the
token that follows. Two restrictions remain:

- A **type** (message, oneof, or enum) may not be named after a base type
  (`u8`, `string`, `bytes`, `null`, ...) or a builtin container (`List`,
  `Map`, `Option`), because type references could not distinguish them.
- An **enum variant** may not be named `UNKNOWN`, which is reserved for the
  special forward-compatibility variant.

## Enums

- Variant values are unsigned 16-bit integers (`0` to `65535`), written in
  decimal, hex, or binary. Values need not be sequential.
- If present, `UNKNOWN` is the last entry and has no value. It marks the
  enum as open: decoders preserve unrecognized values instead of rejecting
  them. An enum without `UNKNOWN` is closed — an API commitment that no
  variants will be added.

## Services and procedures

- A procedure's input and output, when present, MUST each name a
  **top-level message**. Oneofs, enums, base types, containers, and nested
  messages are not allowed. Every HTTP payload is therefore a message,
  which the HTTP binding and the CBOR layout detection rely on.
- A procedure with no input takes no request payload; a procedure with no
  output returns no response payload (see `http_specification.md`).

## Field numbering

Within each message, the field numbers must be exactly `0, 1, ..., N-1`
for a message with `N` fields: sequential, starting at 0, with no gaps and
no duplicates. The same rule applies independently to the variant numbers
of each oneof. Nested definitions are numbered independently of their
parent.

Fields and variants may be declared in any order; only the set of numbers
is constrained.

```
message Ok {
  b@1: string,
  a@0: u32,
}

message Bad {        // error: gap (no field 1)
  a@0: u32,
  c@2: string,
}

message AlsoBad {    // error: must start at 0
  a@1: u32,
}
```

Rationale: field numbers double as positions, so encodings may represent a
message as a fixed-order array (or a CBOR array) instead of a keyed object.
Fields may only ever be *appended*; a field's number can never be freed or
reused.

## Reserved fields

A field or oneof variant that is no longer used is replaced by a
`reserved` declaration, which keeps its name and number but has no type:

```
message User {
  id@0: string,
  reserved nickname@1,
  display_name@2: string,
}
```

- A reserved field still occupies its number, so it counts toward the
  `0..N-1` numbering rule.
- Its name and number are reserved: no other field or variant in the same
  message or oneof may use either. (Old peers may still send the old value
  under that name or number.)
- Code generators emit nothing for a reserved field.
- Encoders never send a value for it; decoders ignore any value received
  for it. For oneofs, receiving a reserved variant is a decode error, since
  there is no value to decode it into. Per-encoding details are in
  `json_mapping_specification.md` and `cbor_specification.md`.

Reserving a field is only wire-compatible with older readers if the field
was `Option<T>` (they see `None`). To retire a required field:

1. Change `T` to `Option<T>` and keep always sending it (a present
   `Option<T>` encodes identically to `T`).
2. Stop sending it once older readers tolerate `None`.
3. Replace it with `reserved`.

## Deprecation

Message fields, oneof variants, enum variants (other than `UNKNOWN`), and
procedures may be marked `deprecated`:

```
service Weather {
  // Use current_conditions instead; removal planned for v3.
  deprecated GET current_weather(GetCurrentWeather) -> PointConditions;
}

message User {
  id@0: string,
  // Superseded by contact.email. Readers should stop relying on it;
  // writers must keep setting it until all readers have migrated.
  deprecated email@1: string,
}
```

- **No wire effect.** A deprecated item is encoded, decoded, and validated
  exactly as before; a required field stays required. Deprecating is
  therefore always backward compatible.
- A deprecated field may be required. This is expected while older peers
  still require it: writers must keep sending it until those peers are
  gone (see the retirement steps under Reserved fields).
- Code generators emit the target language's deprecation marker on the
  generated field, variant, or client method (e.g. Rust `#[deprecated]`,
  TypeScript/JSDoc `@deprecated`, Go `// Deprecated:`). Generated code that
  itself touches deprecated items (encoders, decoders, server stubs) must
  suppress the resulting warnings. Server stubs still require deprecated
  procedures to be implemented.
- The reason and any follow-up action belong in the item's doc comment
  (see Comments); generators include it in the deprecation marker or
  documentation where the target supports it.
- `deprecated` cannot be combined with `reserved`, and types (messages,
  oneofs, enums, services) cannot themselves be deprecated — deprecate the
  fields and procedures that use them instead.

## Schema evolution

A change is **compatible** if peers built from the old and new schema can
still exchange data in *both* directions — old writer to new reader, and
new writer to old reader — in every encoding (`json`, `cbor`,
`cbor-positional`). Every other change is **breaking** and requires all
peers to upgrade together.

Wire compatibility is about structure only: type names never appear on the
wire, while field names, oneof variant names, field numbers, enum values,
and procedure names and verbs do. A change can be wire-compatible yet still
**source-breaking** — generated code changes, so code using it must be
updated — which is noted below.

| Change | Wire | Notes |
|---|---|---|
| Add a field of type `Option<T>` (next number) | compatible | Old readers ignore it; new readers see `None` from old writers. |
| Add a required (non-`Option`) field | **breaking** | New readers reject data from old writers. |
| Change a field from `T` to `Option<T>` | compatible | Only while writers keep sending it; omitting it later breaks old readers. Source-breaking. |
| Change a field from `Option<T>` to `T` | **breaking** | Old writers may omit it. |
| Replace an `Option<T>` field with `reserved` | compatible | Old readers see `None`. |
| Replace a required field with `reserved` | **breaking** | Old readers require it; use the three-step retirement under Reserved fields. |
| Delete a field (even the last one) | **not allowed** | Use `reserved`; deleting frees the number for accidental reuse. |
| Change a field's or variant's type | **breaking** | Including integer widening (e.g. `i32` → `i64` changes the JSON form). |
| Change a field or variant number | **breaking** | |
| Rename a field or oneof variant | **breaking** | Names are keys in `json` and `cbor`. |
| Add an enum variant to an enum with `UNKNOWN` | compatible | Old readers preserve the value as unknown. |
| Add an enum variant to an enum without `UNKNOWN` | **breaking** | Old readers reject the new value. |
| Remove an enum variant | **breaking** | Old writers may still send it (unless the enum has `UNKNOWN`). Never reuse its value. |
| Change an enum variant's value | **breaking** | |
| Rename an enum variant | compatible | Enums are integers on the wire. Source-breaking. |
| Add `UNKNOWN` to an enum | compatible | |
| Remove `UNKNOWN` from an enum | **breaking** | |
| Add a oneof variant | **breaking** | Old readers reject the unknown variant. Safe only once every reader has upgraded. |
| Replace a oneof variant with `reserved` | **breaking** | New readers reject it from old writers. Safe only once every writer has stopped sending it. |
| Add or rename a message, oneof, or enum; move a type between scopes | compatible | Type names are not on the wire. Renames and moves are source-breaking. |
| Reorder declarations | compatible | |
| Add a procedure or service | compatible | |
| Remove or rename a procedure, or change its verb | **breaking** | The URL or method changes. |
| Add or remove a procedure's input or output | **breaking** | |
| Change `base_url` | **breaking** | Unless the old URLs keep being served. |
| Mark anything `deprecated`, or edit comments | compatible | |

## Comments

- `//` starts a line comment, which runs to the end of the line.
- **Doc comments**: one or more consecutive `//` lines immediately preceding
  a declaration (a type, field, variant, service, or procedure) with no
  blank line in between are that declaration's documentation. They are
  part of the parsed document and passed to code generators, which emit
  them as the target language's doc comments.
- Other comments (trailing comments, or comments separated from the next
  declaration by a blank line) are ignored.
