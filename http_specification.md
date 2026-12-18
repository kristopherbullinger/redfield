# Redfield HTTP Binding Specification

This document specifies how redfield services map to HTTP. JSON is the sole
payload encoding (see `json_mapping_specification.md`); this spec covers
paths, methods, parameters, and responses.

## URL structure

- A procedure's URL is `{base_url}/{procedure_name}`.
- `base_url` is the optional per-service prefix declared in the schema
  (e.g. `base_url = "https://api.example.com/v1/weather"`). If absent, the
  path is `/{procedure_name}` relative to the service's host.
- The procedure name is used **verbatim** — no case transformation, no
  kebab-case conversion. Matching is exact and case-sensitive.
- No trailing-slash tolerance: `/get_weather` and `/get_weather/` are
  different paths.
- Procedure names must be unique within a service (already enforced by the
  schema), which guarantees unique paths per verb. Note that `GET foo` and
  `POST foo` cannot coexist — they would collide on path.

## GET procedures

- The entire input message is encoded as a single query parameter named
  `message`:

  ```
  GET /get_weather?message=%7B%22location%22%3A%7B%22zipcode%22%3A%2290210%22%7D%7D
  ```

- The parameter value is the **percent-encoded JSON serialization** of the
  input message, encoded per `json_mapping_specification.md`.
- A procedure with no input type takes no `message` parameter.
- Exactly one `message` parameter is allowed; zero or multiple is an error.
- Other query parameters are ignored.
- GET is for reasonably-sized inputs; the practical URL length limit
  (~8KB, intermediary-dependent) applies to the whole URL. Large inputs
  belong in POST procedures.

## POST procedures

- The input message is the **request body**: a JSON document encoded per
  `json_mapping_specification.md`.
- Requests with a body MUST use `Content-Type: application/json`.
- A procedure with no input type has no request body.

## Responses

- The output message is the **response body**: a JSON document encoded per
  `json_mapping_specification.md`.
- Successful procedures with an output type return `200 OK`.
- Procedures with no output type return `204 No Content`.
- Responses always use `Content-Type: application/json` when a body is
  present.

## Errors

Redfield uses a discrete set of error codes, lifted from the ConnectRPC /
gRPC canonical set. Each code maps to a fixed HTTP status code. Error
responses MAY include a JSON body of the form:

```json
{ "code": "invalid_argument", "message": "optional human-readable detail" }
```

- `code` is always present when a body is returned and MUST be one of the
  codes below.
- `message` is optional; omit the member when there is nothing useful to
  say. Bodies themselves are optional — a response may carry only the HTTP
  status.

| Redfield code | HTTP status |
|---|---|
| `canceled` | 499 |
| `unknown` | 500 |
| `invalid_argument` | 400 |
| `deadline_exceeded` | 504 |
| `not_found` | 404 |
| `already_exists` | 409 |
| `permission_denied` | 403 |
| `resource_exhausted` | 429 |
| `failed_precondition` | 400 |
| `aborted` | 409 |
| `out_of_range` | 400 |
| `unimplemented` | 501 |
| `internal` | 500 |
| `unavailable` | 503 |
| `data_loss` | 500 |
| `unauthenticated` | 401 |

Protocol-level failures use these codes: malformed JSON or `message`
parameter → `invalid_argument` (400); unknown procedure path → `not_found`
(404); unsupported HTTP method → `unimplemented` (the HTTP status remains
405 per HTTP semantics, with `unimplemented` as the code if a body is
returned); unexpected server failures → `internal` (500).

Domain-level errors are NOT required to use this envelope — services may
express them in the schema (e.g. via a `oneof` in the output type) and
return them as normal `200` responses. Implementations MAY also use the
envelope for domain errors when a non-2xx status is more appropriate.

## Canonical encoding

For cache coherence, encoders SHOULD emit JSON object keys in sorted order
(see `json_mapping_specification.md`). Since the entire GET input is in the
URL, deterministic encoding produces deterministic URLs and therefore stable
CDN cache keys.
