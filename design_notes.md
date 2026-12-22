# Redfield Design Notes

Working notes on the schema language (`schema_specification.md`), encodings
(`json_mapping_specification.md`, `cbor_specification.md`), HTTP binding
(`http_specification.md`), and codegen architecture. Captures review
feedback and open design questions. Not a spec — decisions still being made.

## 1. Language syntax review

### Strengths

- Explicit field numbers (`name@0:`) with tag-based encoding give protobuf-style
  forward compatibility without protobuf's complexity.
- `oneof` + `null` is an elegant optionality story; `null` having a dedicated
  wire type (13) is a nice touch.
- `UNKNOWN` enum sentinel with explicit placement rules makes API commitment
  visible in the schema.
- Fixed-size lists (`List<T, N>`) map naturally to cases like `latlong` and
  `color_rgb`.
- Scope discipline (GET/POST only, no streaming) keeps the design coherent.
- Dogfooded `redfield.rdf` (Document schema expressed in redfield for the
  plugin protocol) is a good architectural touch.

### Issues and open questions

- **HTTP binding** — now specified in `http_specification.md`.
- **Container syntax (DECIDED).** Builtin containers are `List<T>`
  (unsized), `List<T, N>` (fixed-size), `Map<K, V>`, and `Option<T>`. The
  specs and README use this form. The parser and `testdata/` still use the
  interim `Array<T, N>` spelling and need updating to match.
- **Imports (DEFERRED for MVP).** A document is self-contained; see
  section 9. The parser still implements `import` (sibling `<stem>.rdf`),
  and `testdata/imports` plus `documents/imports_*.rdf` exercise it; both
  are now outside the spec.
- **Mixed terminators.** Fields/enum variants end with `,`; procedures and
  `base_url` end with `;`. Consistent within each construct but
  arbitrary-looking; protobuf uses `;` uniformly.
- **Keyword capitalization inconsistent.** `List`, `Map`, `GET`, `POST`,
  `UNKNOWN` are capitalized; `message`, `service`, base types are lowercase.
- **Field numbering (DECIDED).** Message field numbers and oneof variant
  numbers must be exactly `0..N-1` (sequential, no gaps); declaration order
  is free. See `schema_specification.md` and section 7.
- **Nested type definitions complicate codegen.** Arbitrary nesting exists in
  the grammar, but most target languages lack nested types; the
  `redfield-codegen-*` crates will need a naming/mangling scheme, which
  must be decided since it affects the serialized AST.
- **Cross-file name collisions** — moot while imports are deferred.
- **`DocumentV2` draft** in `documents/redfield.rdf` uses a different field
  style (no field numbers, `?` optionals) — leftover experimentation; delete
  or mark.

## 2. Encoding scheme: JSON + binary

> **SUPERSEDED (2026-12): JSON + CBOR.** Binary support is CBOR, in map and
> positional layouts — see section 8 and `cbor_specification.md`. The custom
> wire format (`wireformat_specification.md`) and the `redfield` runtime
> crate (Encode/Decode traits) are retained for reference only. The rest of
> this section is the earlier analysis that led to "JSON-only".

### Motivation

- JSON required for browser clients.
- Binary desired for capable clients; generated code hides complexity.
- Pure-JSON spec is awkward for binary data and raises the unknown-field
  transcoding problem.

### Core asymmetry

- Binary is self-describing at the *value* level (every tag carries a wire
  type; every wire type is self-delimiting) but not at the *field-name*
  level — names exist only in the schema.
- JSON is self-describing at the name level but uninterpretable without a
  schema.
- No format is both human-readable and schema-free. The design question is
  which operations must work without a schema.

### Proposed model: three serialization tiers

1. **Binary** — compact, self-delimiting, schema-free *structurally*;
   field names require schema.
2. **Named JSON** — ergonomic/browser format; field names as keys, natural
   JSON types. Requires schema on both ends.
3. **Raw JSON** — schema-free JSON dialect; keys are field coordinates
   (`"@12/w1"` style). Fully faithful, machine-oriented, debuggable.

Named JSON and binary are two views of the same schema'd value. Raw JSON is
the lingua franca for schema-free transcoding.

### Unknown-field strategy

Rule: **schema-aware services transcode; schema-free services forward.**

- A service that decodes fields must be generated/schema-aware.
- A service that doesn't care about contents forwards bytes + content-type
  untouched (no transcoding).
- JSON↔binary transcoding happens only at schema-aware boundaries.

Generated decoders must retain unknown data (protobuf `UnknownFieldSet`
model):

- Binary decode → retain unknown `(tag, wire_type, raw_bytes)`, re-emit
  verbatim.
- Named JSON decode → retain unrecognized members verbatim
  (`Map<String, Value>` sidecar), re-emit — preserves names through
  JSON-speaking intermediaries.
- Binary → JSON transcode → unknown binary fields (which have no names)
  emitted in raw `"@N/wT"` form.
- JSON → binary → `"@N/wT"` members map straight back to tag + wire type.

### Why `@N` needs the wire type

- Wire types deliberately erase schema-level types (type 1 = u16/i16/enum;
  type 0 = bool/u8/i8). A schema-free transcoder sees only wire type.
- "Smallest fitting wire type" re-encoding breaks fidelity: a `u16` field
  holding `5` would re-encode as type 0 and fail schema-aware decode.
- JSON has one number type; wire integers have six widths — no injective
  map without explicit type.
- Therefore raw form carries field number AND wire type in the key:
  `"@12/w1": 300`. Verbose but a power-user/debugging path; named JSON
  stays clean.
- Recursive case works: unknown message field →
  `"@4/w10": {"@0/w9": [...], "@1/w4": "aGk"}`.

Canonical value mapping for raw form (to be spec'd): ints → numbers
(64-bit → strings, matching existing rule); bytes/strings →
base64url/string; lists → arrays; messages/oneofs → objects with
`@N/wT` keys; null → `null`; wire type 0 → JSON number (bool-ness is
schema info, not wire info).

### Smaller details raised

- **Null vs. absent**: spec should say key presence = field presence;
  `null` valid only for `Null`-typed fields / oneof members. Otherwise
  reject — prevents silent data loss.
- **Canonical ordering**: encoders emit fields in ascending field-number
  order (binary) / consistent key order (JSON) — deterministic output for
  caching, diffs, tests. Relevant given HTTP caching motivation.
- **i64/u64 as JSON strings**: already spec'd; keep, use same rule in raw
  form.
- **Enums as JSON numbers**: deliberate choice; proto3 JSON uses names —
  numbers are simpler, just be explicit.

### Wire-format reconsideration: field count vs. byte length

- Current spec: message wire types carry *field count*, not byte length.
- Skipping still works (fields self-delimit) but is O(fields) and requires
  full recursive parse of unknown messages.
- Byte-length prefix (protobuf-style) makes skipping O(1); field count can
  be computed while parsing if needed.
- Worth deciding now while format is young — changing later breaks
  compatibility.

## 3. JSON-only scope

> **Partly superseded (2026-12)** by the CBOR decision (section 8): content
> negotiation is back, but the custom wire format and runtime crate remain
> eliminated (CBOR comes from existing libraries).

Adopting JSON as the sole encoding eliminates:

- The entire wire format spec (tags, wire types, length tiers, endianness,
  field-number limits, skip semantics).
- The whole `redfield` runtime crate (`WireType`, `Encode`/`Decode`,
  read/write helpers) and the `encode_decode` module in `redfield-parse`
  (Document serialization to plugins becomes plain `serde_json` — no
  length-prefix framing, no dual serialization drift).
- Content negotiation and the dual-format transcoding matrix.
- The original unknown-field problem mostly evaporates: names are
  self-describing in JSON, so unknown members are preserved verbatim by a
  `Map<String, Value>` sidecar — including names.

What remains unchanged: the IDL, parser, scope/import resolution,
indirection analysis, HTTP binding (still deferred), and the JSON mapping
spec (names as keys, null-vs-absent, i64/u64 as strings, enums, bytes as
base64url, NaN/Infinity, canonical ordering).

Costs accepted: ~2–5x payload size vs. binary, base64 overhead (~33%) on
`bytes`, slower parse. Judged acceptable for "simple request-response
services"; gzip mitigates. JSON-first preserves optionality — a binary
content type can be added later without breaking anything.

The typed-key idea (`i8@12:myfieldname`) remains useful as an optional
self-describing JSON form for schema-free tooling and forward-compat
payloads, but is not load-bearing under JSON-only.

## 4. Binary format options

> **Resolved (2026-12): CBOR** — see section 8. With sequential field
> numbers (section 7) the schema supplies the meaning and CBOR is only the
> container, so the "forfeits the schema-first benefit" objection below no
> longer applies.

Candidate formats considered:

- **Protobuf wire format emitted by codegen** — best "don't invent it"
  option: standard, self-delimiting, field-numbered, forward-compatible.
  Mapping caveats: no fixed-size lists (fixed count unenforceable), enums
  must start at 0, presence semantics differ. Could also compile schema →
  `.proto` + protoc/prost for full interop at the cost of protobuf's IDL
  constraints.
- **Serde binary formats (bincode, postcard)** — nearly free via existing
  derives but WRONG: positional encoding without field numbers breaks
  forward compatibility. Rejected.
- **MessagePack / CBOR / BSON** — schema-free; would encode names (verbose)
  or numbers (reinvents tagging). Forfeit the schema-first benefit.
- **Avro / FlatBuffers / Cap'n Proto** — bring their own IDL/format/ecosystem.

Note: every existing binary format either ignores the schema or imports
another IDL — the ~150-line wire spec was already a minimal fit. Decision
can be deferred safely since JSON-first forecloses nothing.

## 5. Generics (deferred — full spec in `generics_specification.md`)

User-defined generics (`ResponseThing<Pet>`) considered and deferred —
purely a codegen ergonomics feature (no wire/JSON impact), duplication cost
is low at target scope, and every major service IDL (protobuf, FlatBuffers,
Cap'n Proto, Avro) omits them. `oneof` covers the Result/envelope pattern.
Additive later: nothing written today conflicts.

Deliberately restricted parametric system — substitution only, no inference,
no bounds, no variance, no partial application. Special cases banned because
JSON cannot express them (`Option<Option<T>>`, `Option` in oneofs). The
occurs check guarantees a finite instantiation set so non-generic targets
can always emit concrete per-instantiation types. See
`generics_specification.md` for the full draft spec.

Syntax decision for forward-compatibility: **builtin containers use the
`Name<Args>` form** — `List<T>` (unsized), `List<T, N>` (fixed-size),
`Map<K, V>`, `Option<T>` — so user generics
`Foo<Bar>` slot in later with no migration.

Generics rules (decided):

- Type parameters are scoped to their definition; procedures can only
  reference *fully-applied* generics — automatic since `T` is unbound at
  top level. No partial application anywhere.
- The instantiation graph reachable from service endpoints must be finite
  (occurs check: disallow e.g. `Json<T>` containing `Json<List<T>>`) so
  non-generic targets can enumerate concrete instantiations.
- Non-generic languages get per-instantiation concrete types via a defined
  name-mangling scheme (`ResponseThingPet` vs `ResponseThing_of_Pet` — pick
  early, it's API surface). Generic-capable targets may emit real generics;
  both paths needed regardless.
- JSON encoding is unaffected by generics — pure codegen concern.

`Option<T>` replaces the `?` optional marker: folds optionality into the
same `Name<Args>` builtin grammar (it is literally a generic builtin).
Rules: no `Option<Option<T>>`, no `Option` in oneof variants (presence is
already optional), no `Option<null>`; `Option` inside List/Map
values permitted (JSON null elements).

Caveats:

- `List<T, N>` needs a value-level (const) param; most languages lack
  uniform const generics — treat `List` (and likely `Map` on some targets) as
  permanent builtins rather than "re-implemented as generics."
- `Map<K, V>`: constrain `K` to scalar types (string | integer | bool);
  non-string keys are stringified (decided in `json_mapping_specification.md`).
- Parser currently spells the fixed-size form `Array<T, N>`; it needs
  updating to `List<T, N>` (see section 1).

## 6. Codegen / plugin architecture notes

- `Document` has both serde (JSON) and `redfield::Encode` impls, but the
  redfield path has `todo!()`s (`UserType`, `Container`, `BaseOrUser`) and
  `rdfc` currently sends JSON length-prefixed over stdin — not the redfield
  encoding `notes.txt` describes. Pick one canonical AST interchange format;
  the two representations are already drifting (`out.txt` shows stale
  `wrappers`/`BaseOrUserType` names).
- `requires_indirection` in the public AST is a Rust-codegen concern
  (`Box<T>`) baked into a language-agnostic schema; other targets may want
  different policies. Consider deriving per-target instead.
- `rdfc` plugin protocol: parse+validate → serialized docs via stdin →
  plugins respond with output files (per `notes.txt` / `rdf_gen.yml`).

## 7. Sequential field numbers, CBOR, and positional encoding

**Decision (2026-12):** message field numbers and oneof variant numbers must
be exactly `0..N-1`. Declaration order in the source is unconstrained.

Motivation: the positional CBOR encoding (section 8), where a message is an
array indexed by field number instead of a keyed object (compact; no field
names on the wire), and a oneof is `[variant, value]`.

Consequences:

- Schema evolution is **append-only**. A new field takes number `N`. Field
  numbers are never freed or reused.
- Positional decoders must ignore extra trailing elements (newer writer,
  older reader) — the positional analogue of "unknown members are ignored".
- Fields appended later must be `Option<T>` so that newer readers accept
  shorter arrays from older writers (same rule as JSON today: adding a
  required field is never compatible). Positional encoders may then truncate
  trailing absent `Option` fields.
- Positional encodings depend on every element being self-delimiting (true
  for JSON and CBOR arrays). This is what distinguishes it from the rejected
  bincode/postcard approach in section 4.

### Retiring fields: `reserved` (DECIDED 2026-12)

`reserved name@N,` replaces a retired field or oneof variant: it keeps the
slot (still counts toward `0..N-1`) and reserves both name and number; no
code is generated. Encoders never send it (omitted in JSON / `cbor`, `null`
in its `cbor-positional` slot, truncated if trailing); decoders ignore it
(a reserved oneof variant is a decode error). Specified in
`schema_specification.md`, `json_mapping_specification.md`, and
`cbor_specification.md`. Originally proposed as `removed`; renamed to match
the familiar protobuf term.

Retiring is only wire-compatible if the field was `Option<T>`; the
three-step migration for required fields is in `schema_specification.md`.
The compiler cannot see history, so enforcing it needs a schema-diff
("breaking change") check comparing old and new documents — future tool.

### Deprecating: `deprecated` (DECIDED 2026-12)

Specified in `schema_specification.md` ("Deprecation", "Comments").

- Prefix keyword on message fields, oneof variants, enum variants (not
  `UNKNOWN`), and procedures. Not on types — deprecating a type really means
  deprecating its uses, and a deprecated type referenced by a
  non-deprecated field makes generated code warn against itself (e.g. Rust).
- No wire effect; always backward compatible. Deprecated + required is
  allowed and expected: writers keep sending the field while older readers
  still require it. No compiler warning for it.
- The reason / follow-up action lives in the doc comment above the item —
  no `deprecated("...")` argument. This made doc comments part of the
  language: consecutive `//` lines directly above a declaration are carried
  into the AST and emitted by codegen.
- Codegen: Rust `#[deprecated]` (generated impls need
  `#[allow(deprecated)]`), JSDoc `@deprecated`, Go `// Deprecated:`
  paragraph, Python: PEP 702 `@deprecated` on client methods, docstring note
  for fields. Server stubs must still implement deprecated procedures.
- Not doing: `reserved` for enum variants; the RFC 9745 `Deprecation` HTTP
  header (needs dates in the schema).
- Implementation impact: the lexer currently discards comments, and the AST
  needs `deprecated: bool` on `MessageField`, `OneOfVariant`, `EnumVariant`,
  `Procedure`, plus a `doc: Option<String>` on every declaration.

Open questions:

- Reserving a **oneof variant**: old writers may still send it, and new
  readers fail to decode it (current rule: decode error). Alternative: an
  `UNKNOWN` marker for oneofs mirroring enums.

## 8. CBOR encodings

**Decision (2026-12):** redfield supports three encodings. Full spec:
`cbor_specification.md`; HTTP selection: `http_specification.md`.

| Encoding name | Media type | Role |
|---|---|---|
| `json` | `application/json` | Readable, browser-native, the default |
| `cbor` | `application/cbor` | "Binary JSON": same keys/structure, native ints/floats/bytes |
| `cbor-positional` | `application/cbor` | Most compact; needs the schema |

Decisions and rationale:

- **Positional JSON: rejected.** It gives up JSON's readability, while CBOR
  positional is smaller anyway; gzip already removes most of the key-name
  overhead from JSON bodies. Its strongest argument (shorter GET URLs) is
  covered by base64url CBOR GET inputs (below).
- **CBOR map keys are field names (text), not field numbers.** Integer keys
  would make CBOR map nearly redundant with CBOR positional (both compact,
  both schema-dependent; they differ by ~1 byte per present vs. absent
  field). Name keys give it a distinct role: same structure as JSON, viewable
  with generic CBOR tools. The usual argument for integer keys — renaming a
  field without breaking the wire — is moot while JSON (keyed by name) is
  supported.
- **Caveat on schema-free conversion:** a generic CBOR↔JSON converter keeps
  structure and names, but not redfield's scalar conventions (64-bit ints as
  strings, base64url `bytes`, float specials as strings, stringified
  `Map` keys). Good for viewing/logging; exact transcoding needs the schema.
- **Enums**: integer values in every encoding (see section 9). Originally
  names in JSON / `cbor` with both forms accepted on decode.
- **Positional messages**: `None` → `null` in its slot; trailing `None`
  `Option` slots MUST be truncated (one canonical form); extra trailing
  elements are ignored (forward compatibility).
- **Deterministic CBOR** per RFC 8949 §4.2.1 (SHOULD, like JSON's sorted
  keys). Its key order (shorter keys first) differs from JSON's.
- **One media type for both CBOR layouts; layout is detected.** Every
  payload is a message, so the top-level item is a map (`cbor`) or an array
  (`cbor-positional`). No custom media type needed.
- **One layout per payload.** Every message/oneof must use the top-level
  layout; mixing is a decode error. No extra decoder code (each layout's
  decoders simply expect their own shape), makes "reply in the request's
  layout" well defined, and avoids lenient-decoder drift.
- **Response encoding selection** (modeled on Twirp / ConnectRPC):
  - Request with a body → reply in the request's encoding (and layout).
  - No body (GET, POST without input) → `?encoding=json|cbor|cbor-positional`
    query parameter, default `json` (ConnectRPC uses an `encoding` query
    parameter for GET the same way).
  - `Accept` is not used: the URL is already every CDN's cache key, while
    `Vary: Accept` is poorly supported and fragments caches.
  - Clients SHOULD put `message` first, `encoding` second, and omit
    `encoding=json`, so each request has one URL. Servers accept any order.
- **GET inputs use the `encoding` parameter too** (ConnectRPC-style):
  `?message=` is percent-encoded JSON for `json`, unpadded base64url CBOR
  for `cbor` / `cbor-positional`. Briefly specified as "GET inputs always
  JSON" (one URL per input across client types), but the response encoding
  is already in the URL, so the cache is split by encoding regardless —
  letting the input follow it costs no cache efficiency and gives compact
  URLs to CBOR clients. Trade-off accepted: CBOR GET URLs aren't readable
  in logs.
- **Error bodies are always JSON**: errors can come from before negotiation
  or from non-redfield infrastructure.
- Servers MUST support `json` and SHOULD support both CBOR encodings.

Open questions:

- CBOR conformance cases in `testdata/` — case format (diagnostic notation?
  hex?) and whether expected CBOR is derived from the JSON `canonical` value.

## 9. MVP scope decisions (2026-12)

Recorded after a review of the four specs for remaining holes.

- **No imports.** A document is self-contained and describes an entire
  service. The `import` grammar and qualified names (`ns.Type`) are removed
  from the spec. Revisit after the MVP; the parser's existing import
  support can stay but is outside the spec.
- **Scope-based visibility.** Types are visible from the same scope and any
  nested scope (message and oneof bodies are scopes); definition order is
  free; no shadowing of enclosing-scope type names; no qualified-name
  syntax for reaching types nested in other messages.
- **Procedure inputs/outputs must be top-level messages** (was enforced by
  the parser but unstated; HTTP and CBOR layout detection depend on it).
- **Enums are integers in every encoding** (`json`, `cbor`,
  `cbor-positional`); names are rejected on decode. Trades wire readability
  for one rule everywhere; names live in the schema and generated code.
  Side effects: fixes the "encode an unknown value by name" contradiction,
  and renaming an enum variant becomes wire-compatible.
- **Canonical JSON = RFC 8785 (JCS)**, plus: `f32` is widened exactly to
  `f64` before formatting (native everywhere, e.g. `Math.fround`; costs
  output like `1.100000023841858`); canonical decimal form for 64-bit
  integer strings and integer `Map` keys. A JSON GET `message` is
  percent-encoded with the RFC 3986 unreserved set, uppercase hex, `%20`
  for space.
- **JSON numbers are range-checked on decode** (briefly decided otherwise,
  then reversed): integer fields need an integral in-range value (`1.0`
  accepted), including 64-bit strings and integer `Map` keys; `f32` rounds
  to nearest and rejects finite values beyond the `f32` range. Matches
  CBOR, which also rejects out-of-range integers.
- **Schema evolution table** added to `schema_specification.md`:
  "compatible" means both directions in every encoding; source-breaking
  changes are called out separately. Notable rows: adding a oneof variant
  is breaking; deleting a field (even the last) is not allowed — reserve it.
- **Uninstantiable types** (required self-recursion, oneofs with no usable
  variants) are rejected by the parser; not specified.
- **base64url is unpadded everywhere** (JSON `bytes`, CBOR GET `message`);
  decoders accept padded or unpadded. Padding is redundant, costs `%3D` per
  `=` in canonical URLs, and matches JOSE and RFC 8949 §6.1 CBOR→JSON.
  Resolves the earlier open question about accepting unpadded input.
- **Server concerns stay out of the spec**: GET side-effect rules,
  `Cache-Control`, CORS / `OPTIONS`, path collisions between services
  without `base_url`, `base_url` trailing slashes.
- **Keywords may be used as names** (fields, variants, procedures,
  services), disambiguated by the following token. Exceptions: type names
  may not be base-type or builtin-container names, and no enum variant may
  be named `UNKNOWN`.
