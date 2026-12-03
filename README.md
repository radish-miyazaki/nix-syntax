# nix-syntax

[![CI](https://github.com/radish-miyazaki/nix-syntax/actions/workflows/ci.yml/badge.svg)](https://github.com/radish-miyazaki/nix-syntax/actions/workflows/ci.yml)
[![Coverage](https://coveralls.io/repos/github/radish-miyazaki/nix-syntax/badge.svg?branch=main)](https://coveralls.io/github/radish-miyazaki/nix-syntax?branch=main)
[![Release](https://img.shields.io/github/v/release/radish-miyazaki/nix-syntax)](https://github.com/radish-miyazaki/nix-syntax/releases)
[![opam](https://img.shields.io/badge/opam-nix--syntax-blue)](https://ocaml.org/p/nix-syntax)
[![License](https://img.shields.io/github/license/radish-miyazaki/nix-syntax)](LICENSE)

A parser for the [Nix](https://nixos.org) expression language, written in OCaml.

It was called flocaml until version 0.1.2.

nix-syntax reads Nix expressions into a syntax tree that follows the concrete syntax. Nothing is desugared, parentheses are kept, and every node carries its source location. Comments are collected alongside the tree, and the source can also be read as a lossless list of tokens. This makes it suitable for tools that inspect or rewrite Nix files.

## Status

nix-syntax is in early development, and its API may still change.

On every `.nix` file in nixpkgs, nix-syntax produces the same expressions as `nix-instantiate --parse`. `test/oracle/compare.sh DIR` runs this comparison on the files under `DIR`, and `test/oracle/cases.sh` runs it on expressions that Nix rejects after parsing. `test/roundtrip` checks on the same files that printing a tree gives it back, that the tokens give back the source, and that the parser that recovers from errors finds none and returns the same tree.

## Installation

nix-syntax is available from opam.

```sh
opam install nix-syntax
```

To use the library in a dune project, add it to `libraries`.

```dune
(executable
 (name main)
 (libraries nix-syntax))
```

The API documentation is on [ocaml.org](https://ocaml.org/p/nix-syntax/latest/doc/index.html).

## Usage

```ocaml
match Nix_syntax.parse_file "default.nix" with
| Ok { expr; comments } -> Format.printf "%a@." Nix_syntax.Printer.expr expr
| Error e -> Format.eprintf "%a@." Nix_syntax.Syntax_error.pp e
```

`Nix_syntax.Recover` has the same parsers for files that are being edited. They go on after a syntax error and return a tree for the whole input, with `Error` nodes where an expression could not be read, and all the errors.

```ocaml
let { Nix_syntax.Recover.expr; comments; errors } =
  Nix_syntax.Recover.parse_file "default.nix"
```

Besides the parser, the library has the following modules.

| Module | Purpose |
|---|---|
| `Ast` | The syntax tree |
| `Check` | Finds the errors that Nix reports after parsing, such as an attribute defined twice, a duplicate function argument or an unbound variable |
| `Printer` | Prints a tree as Nix source, with the parentheses it needs |
| `Token` | Splits the source into tokens that cover every byte, whitespace and comments included |
| `Ast_iterator`, `Ast_mapper` | Visit and rewrite trees, in the style of OCaml's compiler-libs |
| `Locate` | Finds the nodes at a point of the source |
| `Line_index` | Converts byte offsets to lines and columns in bytes, UTF-16 or code points, for editors |
| `Literal` | Computes the values of string literals and attribute names as Nix does |
| `Ast_printer` | Dumps a tree for debugging |

The `nix-syntax` command gives access to most of them.

```console
$ nix-syntax parse -e '{ a ? 1 }: a + 1'
(Lambda (Param_pattern (a (Int 1))) (Add (Var a) (Int 1)))
$ nix-syntax parse --recover -e '{ a = 1 +; b = 2; }'
(Attrs (Assign (a) (Add (Int 1) Error)) (Assign (b) (Int 2)))
<string>:1:10: unexpected ';'
$ nix-syntax print -e '{a=1;}'
{ a = 1; }
$ nix-syntax tokens default.nix
$ nix-syntax check default.nix
```

Experimental syntax such as the pipe operators `|>` and `<|` is rejected unless enabled with `--feature pipe-operators`, or with `~features` in the API.

## Building

nix-syntax needs OCaml 4.14 or later and dune 3.0 or later.

With Nix, `nix build` builds the package and runs the tests, and `nix develop` gives a shell for working on it.

```sh
nix build
nix develop -c dune test
```

With opam, install the dependencies of the source tree and build with dune.

```sh
opam install . --deps-only --with-test
dune build
```

## License

ISC
