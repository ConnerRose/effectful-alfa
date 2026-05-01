# Effectful ALFA

An interpreter for Effectful ALFA, an extension of Recursive ALFA with algebraic
effects and handlers.

## Building

Requires OCaml (>= 5.0) and Dune (>= 3.0).

```
dune build
```

## Running Examples

Three canonical examples demonstrate the interpreter on standard use cases for
algebraic effects. Each example constructs expressions directly in structural
form (there is no parser).

```
dune exec examples/exceptions.exe
dune exec examples/state.exe
dune exec examples/nondeterminism.exe
```

### Exceptions

A `raise` operation whose handler discards the continuation, modeling
try/catch-style exception handling.

### State

`get` and `set` operations whose handler threads state through the continuation
as a function argument, modeling a single mutable cell.

### Nondeterminism

A `choose` operation whose handler explores both branches (true and false) and
collects results into pairs.
