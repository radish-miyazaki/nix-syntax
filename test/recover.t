With --recover, the parser goes on after a syntax error. The tree has an
Error node where an expression could not be read, and every error is
reported.

  $ cat > missing.nix <<'NIX'
  > {
  >   a = 1 +;
  >   b = 2;
  > }
  > NIX
  $ nix-syntax parse --recover missing.nix
  (Attrs (Assign (a) (Add (Int 1) Error)) (Assign (b) (Int 2)))
  missing.nix:2:10: unexpected ';'
  [1]

An unterminated string is reported at its opening quote, not at the end of
the input, and the errors that follow from it are not reported.

  $ cat > string.nix <<'NIX'
  > {
  >   a = "unterminated;
  >   b = 2;
  > }
  > NIX
  $ nix-syntax parse --recover string.nix
  (Attrs (Assign (a) (String "unterminated;\n  b = 2;\n}\n")))
  string.nix:2:7: unterminated string
  [1]
  $ nix-syntax parse string.nix
  string.nix:2:7: unterminated string
  [1]
  $ nix-syntax parse --recover -e "''a"
  (Indented_string "a")
  <string>:1:1: unterminated string
  [1]
  $ nix-syntax parse --recover -e 'a /* b'
  (Var a)
  <string>:1:3: unterminated comment
  [1]

Missing closing tokens are inserted, and tokens that fit nowhere are skipped.

  $ nix-syntax parse --recover -e '{ a = (1 + 2; b = 3; }'
  (Attrs (Assign (a) (Paren (Add (Int 1) (Int 2)))) (Assign (b) (Int 3)))
  <string>:1:13: unexpected ';'
  [1]
  $ nix-syntax parse --recover -e '[ 1 2 ) 3 ]'
  (List (Int 1) (Int 2) (Int 3))
  <string>:1:7: unexpected ')'
  [1]
  $ nix-syntax parse --recover -e 'if a then b'
  (If (Var a) (Var b) Error)
  <string>:1:12: unexpected end of input
  [1]
  $ nix-syntax parse --recover -e '"a ${b'
  (String "a " (Interpolation (Var b)))
  <string>:1:7: unexpected end of input
  [1]
  $ nix-syntax parse --recover -e ''
  Error
  <string>:1:1: unexpected end of input
  [1]

Errors right after another one are not reported, as they are often caused by
it.

  $ nix-syntax parse --recover -e '{ a = 1 + + + ; b = ; }'
  (Attrs
    (Assign (a) (Add (Add (Add (Int 1) Error) Error) Error))
    (Assign (b) Error))
  <string>:1:11: unexpected '+'
  <string>:1:21: unexpected ';'
  [1]

Errors of the lexer do not stop the parser either.

  $ nix-syntax parse --recover -e '[ a ` 99999999999999999999 (b |> c) ]'
  (List (Var a) Error (Paren (Pipe_into (Var b) (Var c))))
  <string>:1:5: unexpected character "`"
  <string>:1:7: invalid integer 99999999999999999999
  <string>:1:31: experimental feature 'pipe-operators' is disabled
  [1]

Without errors, the output is that of parse.

  $ nix-syntax parse --recover --comments -e '{ a = 1; } # c'
  (Attrs (Assign (a) (Int 1)))
  <string>:1:12: Line "# c"
