# Redfield golden test corpus

Cross-language conformance tests for the JSON mapping and HTTP binding
specs. CBOR cases (`cbor_specification.md`) are not covered yet; their case
format is still to be decided.

Each subdirectory is a self-contained fixture:

- `main.rdf` — the schema (a single self-contained document)
- `cases.json` — test cases for the message types in the schema

## Case format

```json
{
  "cases": [
    {
      "name": "short description",
      "type": "MessageName",
      "expect": "ok",
      "json": { "field": "value" },
      "canonical": { "field": "value" }
    },
    {
      "name": "rejected input",
      "type": "MessageName",
      "expect": "error",
      "json_raw": "{\"field\":01}"
    }
  ]
}
```

Fields:

- `type` — name of a top-level `message` in `main.rdf`.
- `expect` — `"ok"` or `"error"`.
- `json` — the input as a JSON value. Use this whenever possible.
- `json_raw` — the input as an exact JSON *string*. Required when the
  payload cannot be represented as a JSON value or when the exact
  lexical form matters (e.g. number formatting).
- `canonical` — for `expect: "ok"` cases, the expected result of
  decode → canonical re-encode. Compared **semantically** (parsed JSON
  with recursively sorted keys), not byte-for-byte. If omitted, `json`
  is expected to already be canonical.

## Semantics a harness must implement

- `expect: "ok"`: `json`/`json_raw` must decode without error; the
  decoded value re-encoded canonically must equal `canonical` (or `json`
  when `canonical` is absent). This single check covers both directions:
  decoding is exercised by the parse, encoding by the re-encode.
- `expect: "error"`: decoding must fail. The `name`/`error` fields may
  describe the expected failure but harnesses need not match on them.
- Canonical encoding rules are in `json_mapping_specification.md`:
  RFC 8785 (JCS) serialization, `Option` fields omitted, enums as
  integers, `u64`/`i64` as strings, `bytes` as unpadded base64url, float
  specials as strings.

## Coverage

| Fixture | Covers |
|---|---|
| `scalars` | all base types, 64-bit ints, float specials, base64url (padded input accepted, unpadded canonical), `null` type |
| `optionals` | `Option` presence rules, `Option` in `List`/`Map` |
| `containers` | `List`, `List<T, N>` arity, nested containers, `Map` key types |
| `oneofs` | variant objects, `null` variants, empty/extra-member errors |
| `enums` | integer form, names rejected, `UNKNOWN` handling |
| `messages` | nesting, recursion, required fields, unknown members |
| `services` | service + procedure declarations (for HTTP-level tests) |
| `imports` | **deferred** — imports are not part of the MVP spec; this fixture is kept for when they return |
