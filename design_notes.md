# Redfield Design Notes

Working notes on the schema language (`schema_specification.md`), wire format
(`wireformat_specification.md`), and codegen architecture. Captures review
feedback and open design questions. Not a spec — decisions still being made.

## 1. Language syntax review

### Strengths

- Explicit field numbers (`name@0:`) with tag-based encoding give protobuf-style
  forward compatibility without protobuf's complexity.
- `oneof` + `null` is an elegant optionality story; `null` having a dedicated
  wire type (13) is a nice touch.
- `UNKNOWN` enum sentinel with explicit placement rules makes API commitment
  visible in the schema.
- Fixed-size lists (`List<T; N>`) map naturally to cases like `latlong` and
  `color_rgb`.
- Scope discipline (GET/POST only, no streaming) keeps the design coherent.
- Dogfooded `rdf_gen.rdf` (Document schema expressed in redfield for the
  plugin protocol) is a good architectural touch.

### Issues and open questions

- **HTTP binding unspecified** — *deferred by design.* Procedures have verb,
  name, input, output, but no path/query/body/error mapping. To be specified
  once the rest of the design settles; expected to be straightforward but
  must be precise (where does input go for GET? how are errors represented?).
- **`List` syntax drifts across docs.** README uses `[2]f64`, EBNF uses
  `list = "[" [ decimal_number ] ] "]"`, parser/wire spec implement
  `List<f64; 2>`. Recommend standardizing on `List<T; N>` and updating the
  README/EBNF.
- **Field-number limit mismatch.** Wire spec says max is `u16::MAX >> 4 =
  4095`; parser uses `u16::MAX >> 3 = 8191`. 4095 is correct given the 4-bit
  wire-type field.
- **`f32`/`f64` in spec but not lexer.** EBNF `base_type` and wire-format
  table include floats; `BASE_TYPES_TOKENS` and `BaseType` have no float
  variants. Implement or mark reserved.
- **`Map` is half-added.** `KeywordMap` exists in the lexer and a `DocumentV2`
  draft uses `Map<string, Service>`, but no `map` in EBNF and no `Container`
  variant. Decide: spec it or remove the token.
- **Import syntax vs. EBNF.** EBNF says `import ident`, which can't express
  paths; implementation resolves `import foo` to sibling `foo.rdf`. Document
  the actual rule (sibling file by stem? relative paths? alias required on
  collision?).
- **Mixed terminators.** Fields/enum variants end with `,`; procedures,
  imports, `base_url` end with `;`. Consistent within each construct but
  arbitrary-looking; protobuf uses `;` uniformly.
- **Keyword capitalization inconsistent.** `List`, `Map`, `GET`, `POST`,
  `UNKNOWN` are capitalized; `message`, `service`, base types are lowercase.
- **Field number 0 allowed.** Deliberate decision needed; 0 often reads as
  "unset" in generated code.
- **Nested type definitions complicate codegen.** Arbitrary nesting exists in
  the grammar, but most target languages lack nested types; `generate.rs`
  has `// TODO: create namespace and child items`. Naming/mangling scheme
  must be decided since it affects the serialized AST.
- **Cross-file name collisions.** Per-document uniqueness is checked, but
  imported documents exporting same-named types, duplicate service names
  across documents, and same-stem filenames in different dirs are unchecked.
- **`DocumentV2` draft** in `rdf_gen.rdf` uses a different field style —
  leftover experimentation; delete or mark.
- **`Cargo.toml`** lists `"redfield"` as a workspace member twice.
- Wire spec wording: "maximum number of fields" should be "maximum field
  number" (4095).

## 2. Encoding scheme: JSON + binary

> **DECISION (2025-12): JSON-only for now.** Binary wire format deferred —
> see "Binary format options" below. `wireformat_specification.md` is retained
> as a draft/reference but is not the current plan. The `redfield` runtime
> crate (Encode/Decode traits) is likewise deferred.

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
- **Duplicate JSON keys**: pick last-wins or reject.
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
base64url, NaN/Infinity, canonical ordering, duplicate keys).

Costs accepted: ~2–5x payload size vs. binary, base64 overhead (~33%) on
`bytes`, slower parse. Judged acceptable for "simple request-response
services"; gzip mitigates. JSON-first preserves optionality — a binary
content type can be added later without breaking anything.

The typed-key idea (`i8@12:myfieldname`) remains useful as an optional
self-describing JSON form for schema-free tooling and forward-compat
payloads, but is not load-bearing under JSON-only.

## 4. Binary format options (deferred TODO)

If binary is added later as an opt-in content type, candidate formats:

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
`Name<Args>` form** — `List<T>` (unsized), `Array<T, N>` (fixed-size,
replaces `List<T; N>`), `Map<K, V>`, `Option<T>` — so user generics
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
already optional), no `Option<null>`; `Option` inside List/Array/Map
values permitted (JSON null elements).

Caveats:

- `Array` needs value-level (const) params; most languages lack uniform
  const generics — treat `Array` (and likely `Map` on some targets) as
  permanent builtins rather than "re-implemented as generics."
- `Map<K, V>`: constrain `K` to scalar types (string | integer | bool);
  JSON object keys are strings, so non-string key encoding (stringified vs.
  array of pairs) must be decided in the JSON mapping spec.
- Implementation currently parses `List<T; N>`; spec/parser need updating
  to `Array<T, N>` syntax (doc drift noted in section 1).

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
