# Redfield HTTP Binding Specification

This document specifies how redfield services map to HTTP: paths, methods,
parameters, encodings, and responses.

## Encodings

Payloads use one of three encodings:

| Encoding name | Media type | Spec |
|---|---|---|
| `json` | `application/json` | `json_mapping_specification.md` |
| `cbor` | `application/cbor` | `cbor_specification.md` |
| `cbor-positional` | `application/cbor` | `cbor_specification.md` |

- Both CBOR encodings share one media type. Decoders tell them apart from
  the payload itself: the top-level item is a map (`cbor`) or an array
  (`cbor-positional`) — see `cbor_specification.md`.
- Servers MUST support `json` and SHOULD support both CBOR encodings.
  (Generated servers support all three.)
- Clients may use any encoding the server supports.
- Media type parameters (e.g. `charset`) are ignored when matching.
- The `Accept` request header is not used to select an encoding.

## URL structure

- A procedure's URL is `{base_url}/{procedure_name}`.
- `base_url` is the optional per-service prefix declared in the schema
  (e.g. `base_url = "https://api.example.com/v1/weather"`). If absent, the
  path is `/{procedure_name}` relative to the service's host.
- The procedure name is used **verbatim** — no case transformation, no
  kebab-case conversion. Matching is exact and case-sensitive.
- No trailing-slash tolerance: `/get_weather` and `/get_weather/` are
  different paths.
- Procedure inputs and outputs are always messages (enforced by the
  schema), so every request and response payload is a message.
- A `GET` and a `POST` procedure with the same name share a path; requests
  are routed by method.

## GET procedures

- The entire input message is encoded as a single query parameter named
  `message`. The optional `encoding` parameter (`json`, `cbor`, or
  `cbor-positional`; default `json`) names the encoding of **both** the
  `message` parameter and the response.
- For a procedure with an input type, exactly one `message` parameter is
  required; zero or multiple is an error.
- A procedure with no input type takes no `message` parameter; if one is
  present it is ignored. `encoding` then selects only the response
  encoding.
- At most one `encoding` parameter is allowed.
- Other query parameters are ignored.

### `message` parameter value

- **`json`**: the input serialized as JSON (`json_mapping_specification.md`),
  then percent-encoded.
- **`cbor` / `cbor-positional`**: the input serialized as CBOR in that
  layout (`cbor_specification.md`), then encoded as **base64url without
  padding**, the same rule as JSON `bytes` (`json_mapping_specification.md`).
  The base64url alphabet needs no percent-encoding. Decoders MUST also
  accept padded base64url (`=` written as `%3D`).
- The `message` value is decoded according to `encoding`. For CBOR, a
  payload whose top-level layout doesn't match `encoding` (a map for
  `cbor-positional`, or an array for `cbor`) is a decode error.

```
GET /get_weather?message=%7B%22location%22%3A%7B%22zipcode%22%3A%2290210%22%7D%7D
GET /get_weather?message=gYIBZTkwMjEw&encoding=cbor-positional
```

(Both carry the README's `GetCurrentWeather` with `location = zipcode
"90210"`; the second is the positional CBOR `[[1, "90210"]]`.)

### Canonical URLs

For cache efficiency, every request should have exactly one URL. Clients
SHOULD:

- serialize the input canonically: RFC 8785 JSON for `json`
  (`json_mapping_specification.md`), RFC 8949 deterministic CBOR for the
  CBOR encodings (`cbor_specification.md`);
- for `json`, percent-encode every byte of the UTF-8 JSON except the
  RFC 3986 unreserved characters (`A`–`Z`, `a`–`z`, `0`–`9`, `-`, `.`, `_`,
  `~`), using uppercase hex digits (`%7B`, not `%7b`). A space is `%20`,
  never `+`. (JavaScript's `encodeURIComponent` additionally leaves
  `! ' ( ) *` unescaped; generated clients must escape those too.);
- for CBOR, use unpadded base64url;
- put `message` first and `encoding` second, and omit `encoding` when it is
  `json` (the default).

Servers decode the query string as standard
`application/x-www-form-urlencoded` data and MUST accept parameters in any
order, so they also accept non-canonical forms.

### URL length

- GET is for reasonably-sized inputs; the practical URL length limit
  (~8KB, intermediary-dependent) applies to the whole URL. Large inputs
  belong in POST procedures.

## POST procedures

- The input message is the **request body**, in any supported encoding.
- Requests with a body MUST set `Content-Type` to the body's media type. A
  `Content-Type` the server does not support is answered with HTTP status
  `415 Unsupported Media Type` (code `unimplemented` if an error body is
  returned).
- A procedure with no input type has no request body; like GET, it may use
  the `encoding` query parameter to select the response encoding.

## Responses

- The output message is the **response body**, in the encoding selected as
  described under Response encoding.
- Successful procedures with an output type return `200 OK`.
- Procedures with no output type return `204 No Content`.
- Responses with a body always set `Content-Type` to the encoding used.

### Response encoding

- **Requests with a body** (POST with input): the response uses the same
  encoding as the request body — `json` for a JSON body; for a CBOR body,
  the same layout (`cbor` or `cbor-positional`) as the request. The
  `encoding` query parameter is ignored.
- **Requests without a body** (GET, or POST without input): the response
  uses the encoding named by the `encoding` query parameter — `json`,
  `cbor`, or `cbor-positional` — defaulting to `json` when absent. For GET,
  this is the same encoding as the `message` parameter.
- An `encoding` value that is not one of those three names is an
  `invalid_argument` error (400). A valid name the server does not support
  is answered with HTTP status `406 Not Acceptable` (code `unimplemented` if
  an error body is returned).
- Because the response encoding is determined entirely by the URL (GET) or
  the request body (POST), responses do not vary on request headers and no
  `Vary` header is needed for encoding.

## Errors

Redfield uses a discrete set of error codes, lifted from the ConnectRPC /
gRPC canonical set. Each code maps to a fixed HTTP status code. Error
responses MAY include a body of the form:

```json
{ "code": "invalid_argument", "message": "optional human-readable detail" }
```

- `code` is always present when a body is returned and MUST be one of the
  codes below.
- `message` is optional; omit the member when there is nothing useful to
  say. Bodies themselves are optional — a response may carry only the HTTP
  status.
- Error bodies are **always JSON** (`Content-Type: application/json`),
  regardless of the negotiated encoding — errors can originate before
  negotiation or from infrastructure that knows nothing about redfield.
  Clients MUST check the status code before decoding a body.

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

Protocol-level failures use these codes: malformed request body or
`message` parameter → `invalid_argument` (400); unsupported `Content-Type` →
`unimplemented` (status 415); unrecognized `encoding` value →
`invalid_argument` (400); `encoding` the server does not support →
`unimplemented` (status 406); unknown procedure path → `not_found`
(404); unsupported HTTP method → `unimplemented` (the HTTP status remains
405 per HTTP semantics, with `unimplemented` as the code if a body is
returned); unexpected server failures → `internal` (500).

Domain-level errors are NOT required to use this envelope — services may
express them in the schema (e.g. via a `oneof` in the output type) and
return them as normal `200` responses. Implementations MAY also use the
envelope for domain errors when a non-2xx status is more appropriate.

## Canonical encoding

For cache coherence, encoders SHOULD produce deterministic output:
canonical JSON per RFC 8785 (see `json_mapping_specification.md`) and RFC
8949 deterministic CBOR (see `cbor_specification.md`). Since the entire GET
input is in the URL in canonical form (see Canonical URLs), and the
encoding is the `encoding` parameter in a fixed position, deterministic
encoding produces deterministic URLs and therefore stable CDN cache keys.
Requests using different encodings have different URLs and are cached
separately — which is required anyway, since their responses differ.
