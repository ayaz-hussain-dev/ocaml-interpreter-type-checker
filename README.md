# OCaml Interpreter & Type Checker

A small statically typed functional language implemented in OCaml. The project separates tokenisation, parsing, type checking and evaluation into independent modules.

## Features

- Integer and boolean literals
- Variables and `let ... in ...` bindings
- Arithmetic, equality and less-than expressions
- `if ... then ... else ...`
- Typed functions, closures and higher-order functions
- Static type checking before evaluation
- Unit-style tests for valid programs, invalid programs and edge cases

## Example

```text
let twice = fun (f : int -> int) ->
  fun (x : int) -> f (f x)
in
let add_three = fun (n : int) -> n + 3 in
twice add_three 10
```

Expected output:

```text
type: int
value: 16
```

## Build and run

Install OCaml, opam and Dune, then:

```bash
dune build
dune exec mini-lang -- -e "let x = 6 in x * 7"
dune exec mini-lang -- examples/demo.mini
dune test
```

## Architecture

- `lexer.ml`: converts source text into tokens
- `parser.ml`: recursive-descent parser with operator precedence
- `typechecker.ml`: static type inference/checking using an environment
- `evaluator.ml`: call-by-value evaluator with lexical closures
- `interpreter.ml`: parse → type-check → evaluate pipeline

## Language grammar

```text
expr  := let IDENT = expr in expr
       | if expr then expr else expr
       | fun (IDENT : type) -> expr
       | equality

type  := int | bool | type -> type | (type)
```

Function application is written by adjacency, for example `add 2 3`.
