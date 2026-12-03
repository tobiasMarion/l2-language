# L2 Language

[![CI](https://github.com/tobiasMarion/l2-language/actions/workflows/ci.yml/badge.svg)](https://github.com/tobiasMarion/l2-language/actions/workflows/ci.yml)

A parser, type inference algorithm and big-step evaluator for **L2**, a small functional language with imperative constructs (references, sequencing and `while` loops), written in OCaml.

Final project for *Programming Languages I* (INF05029) at the Federal University of Rio Grande do Sul (UFRGS), 2026/2.

## Architecture

<picture>
  <source media="(prefers-color-scheme: dark)" srcset="docs/architecture/dark.svg">
  <img alt="A source program goes through lexical analysis, which splits the text into tokens; syntax analysis, which checks the grammar and builds the abstract syntax tree; semantic analysis, which rejects ill-typed code and gives the tree its type T; and evaluation, which runs the program with big-step semantics. The parser, the type inference and the evaluator all depend on the shared abstract syntax module." src="docs/architecture/light.svg">
</picture>

The interpreter follows the classic pipeline:

| Phase             | Input → output                  | Specification                                  | File                                                                  |
| ----------------- | ------------------------------- | ---------------------------------------------- | --------------------------------------------------------------------- |
| Lexical analysis  | source text → tokens            | regular expressions (ocamllex)                 | [`lib/lexer.mll`](lib/lexer.mll)                                      |
| Syntax analysis   | tokens → abstract syntax tree   | LR grammar (Menhir)                            | [`lib/parser.mly`](lib/parser.mly), [`lib/parse.ml`](lib/parse.ml)    |
| Semantic analysis | AST → type `T`                  | type system, `Γ ⊢ e : T`                       | [`lib/type_inference.ml`](lib/type_inference.ml)                      |
| Evaluation        | AST and store → value and store | big-step operational semantics, `e, σ ⇓ v, σ′` | [`lib/big_step.ml`](lib/big_step.ml)                                  |

[`lib/interpreter.ml`](lib/interpreter.ml) runs the four phases in order, and [`bin/main.ml`](bin/main.ml) reads the program and prints the result.

The **abstract syntax** (`ast`, `tp`, `bop`) is the module every phase shares: the parser builds it, and the type inference and the evaluator traverse it. It is defined in [`lib/ast.ml`](lib/ast.ml), from the definition given by the course in [`docs/ast_datatypes.md`](docs/ast_datatypes.md). The assignment statement, with L2's syntax, typing rules and semantics, is in [`docs/assignment.pdf`](docs/assignment.pdf).

## Setup

### 1. Install opam, OCaml's package manager

| OS      | Command                                                                     |
| ------- | --------------------------------------------------------------------------- |
| macOS   | `brew install opam`                                                         |
| Linux   | `bash -c "sh <(curl -fsSL https://opam.ocaml.org/install.sh)"`              |
| Windows | `winget install Git.Git OCaml.opam` in PowerShell, then open a new terminal |

### 2. Initialize opam, once per machine

```sh
opam init
```

Answer **yes** when it asks to update your shell configuration. On Windows, accept the defaults it proposes for the Unix tools it needs.

### 3. Clone the repository and create its local switch

```sh
git clone https://github.com/tobiasMarion/l2-language
cd l2-language
opam switch create . 5.5.2 --deps-only --with-dev-setup
```

This creates `_opam/` with the OCaml compiler, dune and the development tools (`ocaml-lsp-server`, `ocamlformat`, `utop`). It takes a few minutes.

### 4. Load the switch in your terminal

Run this whenever you open a terminal in the repository:

| Shell      | Command                                                                  |
| ---------- | ------------------------------------------------------------------------ |
| bash, zsh  | `eval $(opam env)`                                                       |
| fish       | `eval (opam env)`                                                        |
| PowerShell | `(& opam env) -split '\r?\n' \| ForEach-Object { Invoke-Expression $_ }` |

## Usage

From the repository root:

```sh
dune build          # compile
dune exec l2 -- examples/factorial.l2  # run a program from a file
dune exec l2 < examples/factorial.l2   # or from standard input
dune test           # run the tests
dune build --watch  # recompile on every save
dune utop lib       # REPL with the library loaded
dune fmt            # format the code
```

## Editor

Install the [OCaml Platform](https://marketplace.visualstudio.com/items?itemName=ocamllabs.ocaml-platform) extension for VS Code. Open the repository and select the repository's local switch when the extension asks for a sandbox.

## License

[MIT](LICENSE)
