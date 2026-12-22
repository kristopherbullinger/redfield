# Redfield Generics Specification

> **STATUS: DRAFT / DEFERRED — NOT CURRENT PLAN.**
> Generics are designed-for but not yet implemented. The builtin container
> syntax (`List<T>`, `List<T, N>`, `Map<K, V>`, `Option<T>`) already uses the
> `Name<Args>` form so user-defined generics can be added without a syntax
> migration. This document records the intended design so future work doesn't
> have to relitigate it.

## Scope

Generics apply to `message` and `oneof` definitions only. `enum` contains no
type positions and `service` procedures reference already-defined types, so
neither is generic.

```
message ResponseThing<T> {
  data@0: T,
  meta@1: Metadata,
}

oneof Either<L, R> {
  left@0: L,
  right@1: R,
}
```

## Syntax

- Type parameters are declared in angle brackets after the definition name:
  `message Foo<T, U> { ... }`. Parameter names are ordinary identifiers;
  convention (not enforced) is short capitalized names.
- Parameter names share the definition's scope and must not collide with
  top-level or nested type names visible inside the body.
- Uses always supply all arguments explicitly: `ResponseThing<Pet>`,
  `Either<string, Error>`. Bare `ResponseThing` is an error; wrong arity is
  an error.
- Arguments may be any type: base types, user types, builtin containers,
  other generic instantiations, or type parameters of an enclosing generic
  definition (`Wrapper<T> { inner@0: ResponseThing<T> }`).

## Substitution semantics

- Instantiation is capture-avoiding substitution: `Wrapper<Pet>` produces a
  type identical to a hand-written message with `Pet` in place of `T`.
- Substitution applies recursively through containers: `List<T>` with
  `T = Pet` yields `List<Pet>`; `Map<string, ResponseThing<T>>` yields
  `Map<string, ResponseThing<Pet>>`.
- Nested generic definitions inside a generic body may declare their own
  parameters but may NOT capture the outer definition's parameters (v1
  restriction — avoids implicit parameterization of nested names).
- A fixed-size `List`'s size argument is a value, not a type: type
  parameters may not appear in `List<T, N>`'s `N` position.

## Restrictions (deliberate — do not relax without revisiting this doc)

The design goal is the simplest parametric system that covers the use cases.
The following are banned by design:

- **No type inference.** Every argument is written explicitly at every use.
- **No bounds or constraints.** No `T: Message`, no trait bounds. Any type
  may be substituted for any parameter.
- **No variance or subtyping.** Generics are invariant; the language has no
  subtyping anywhere, so there is nothing for variance to interact with.
- **No partial application.** `Foo` and `Foo<A>` (when `Foo` takes 2 params)
  are errors everywhere, including inside other generic bodies.
- **No `Option<Option<T>>`, no `Option` in oneof variants, no
  `Option<null>`** (see `schema_specification.md`).
- **No type parameters in `List<T, N>`'s size position** (it's a value).
- **No nested-type capture of outer parameters** (v1).

### Finiteness / occurs check (required for non-generic targets)

The set of instantiations reachable from service procedure inputs/outputs
must be finite, because languages without generics emit one concrete type
per instantiation. During resolution:

- Substitution must terminate. An **occurs check** rejects any instantiation
  where a parameter occurs inside its own argument, directly or transitively
  (e.g. `JsonList<T> { nested@0: JsonList<List<T>> }` is invalid — `T`
  occurs inside `List<T>`).
- Recursive references through *identical* instantiations are allowed —
  `Node<T> { next@0: Option<Node<T>> }` instantiated as `Node<Pet>` is just a
  recursive type and uses the existing indirection mechanism.
- Instantiation graphs that cycle through ever-larger arguments are rejected
  at schema-compile time, never discovered at codegen time.

## Encoding

Generics have **no effect on the JSON encoding**. `ResponseThing<Pet>`
serializes identically to a hand-written `PetResponse` message — field names
and types only. This is why generics are purely a codegen concern.

## Code generation

- Generic-capable targets (Rust, TypeScript, Go 1.18+, etc.) should emit
  native generic types where idiomatic.
- Non-generic targets emit one concrete type per reachable instantiation.
  Name mangling scheme must be specified per target; candidate form is
  `Foo_Bar` for `Foo<Bar>`, with a validator check that mangled names cannot
  collide with user-defined type names (same issue exists for nested type
  naming — resolve both together).
- The AST (`UserType`, `Message`, `OneOf`) must carry type parameter lists
  and type argument lists so plugins can implement either strategy. This
  changes the `rdf_gen.rdf` document schema — version it accordingly.

## Rationale (why these restrictions)

Generics were deemed worthwhile to design-for because `List<T>` already
proved the `Name<Args>` syntax and envelope types (`PaginatedResult<T>`,
`Response<T>`) are common patterns protobuf users emulate painfully. They
were deferred because they are purely a codegen ergonomics feature.

The restrictions above are deliberate simplifications, not gaps:

- No inference / bounds / variance / partial application means the only
  operation is explicit substitution — locally checkable, no emergent
  behavior, no global reasoning.
- The special cases banned (`Option<Option<T>>`, `Option` in oneofs) are
  constructs JSON cannot distinguish anyway; allowing them would create
  legal-but-meaningless types.
- The occurs check guarantees the fallback path (concrete types per
  instantiation) always exists, so no target language is ever un-supportable.
