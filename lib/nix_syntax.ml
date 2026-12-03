module Location = Location
module Ast = Ast
module Feature = Feature
module Syntax_error = Syntax_error
module Ast_printer = Ast_printer
module Ast_iterator = Ast_iterator
module Ast_mapper = Ast_mapper
module Literal = Literal
module Check = Check
module Printer = Printer
module Token = Token
module Locate = Locate
module Line_index = Line_index
module I = Parser.MenhirInterpreter

type parsed = { expr : Ast.expr; comments : Ast.comment list }

(* One token of each kind, to ask the parser which kinds it would accept. *)
let all_tokens =
  Tokens.
    [
      ID "";
      INT 0L;
      FLOAT 0.;
      STR "";
      IND_STR "";
      IND_STR_ESCAPE "";
      PATH "";
      HOME_PATH "";
      SEARCH_PATH "";
      URI "";
      PATH_END;
      DQUOTE;
      IND_STRING_OPEN;
      IND_STRING_CLOSE;
      DOLLAR_CURLY;
      IF;
      THEN;
      ELSE;
      ASSERT;
      WITH;
      LET;
      IN;
      REC;
      INHERIT;
      OR_KW;
      ELLIPSIS;
      EQ;
      NEQ;
      LT;
      GT;
      LEQ;
      GEQ;
      AND;
      OR;
      IMPL;
      UPDATE;
      CONCAT;
      PIPE_INTO;
      PIPE_FROM;
      PLUS;
      MINUS;
      STAR;
      SLASH;
      NOT;
      QUESTION;
      LBRACE;
      RBRACE;
      LBRACKET;
      RBRACKET;
      LPAREN;
      RPAREN;
      COLON;
      SEMI;
      COMMA;
      DOT;
      AT;
      ASSIGN;
      EOF;
    ]

(* Like Bison, which Nix uses, list the expected tokens only when there are
   few of them. *)
let max_expected = 4

let expected ~features checkpoint position =
  let enabled = function
    | Tokens.PIPE_INTO | PIPE_FROM -> List.mem Feature.Pipe_operators features
    | _ -> true
  in
  let names =
    List.fold_left
      (fun names token ->
        if enabled token && I.acceptable checkpoint token position then
          let name = Lexer.name token in
          if List.mem name names then names else name :: names
        else names)
      [] all_tokens
  in
  if List.length names > max_expected then [] else List.rev names

(* [last] is the last token read together with the checkpoint that it was
   offered to, which is needed to tell what the parser would have
   accepted instead. *)
let rec run ~features lexer last checkpoint =
  match checkpoint with
  | I.InputNeeded _ ->
      let token = Lexer.token lexer in
      run ~features lexer (Some (checkpoint, token)) (I.offer checkpoint token)
  | I.Shifting _ | I.AboutToReduce _ ->
      run ~features lexer last (I.resume checkpoint)
  | I.HandlingError _ -> (
      match last with
      | None -> assert false
      | Some (offered, (token, start, stop)) ->
          let kind =
            Syntax_error.Unexpected_token
              {
                token = Lexer.describe token;
                expected = expected ~features offered start;
              }
          in
          Error { Syntax_error.kind; loc = Location.of_positions (start, stop) }
      )
  | I.Accepted expr -> Ok expr
  | I.Rejected -> assert false

let parse_string ?(filename = "") ?(features = []) source =
  let buf = Sedlexing.Latin1.from_string source in
  Sedlexing.set_filename buf filename;
  let lexer = Lexer.create ~features buf in
  let start, _ = Sedlexing.lexing_positions buf in
  match run ~features lexer None (Parser.Incremental.main start) with
  | Ok expr -> Ok { expr; comments = Lexer.comments lexer }
  | Error _ as e -> e
  | exception Lexer.Error e -> Error e

let parse_channel ?filename ?features ic =
  parse_string ?filename ?features (In_channel.input_all ic)

let parse_file ?features path =
  In_channel.with_open_bin path (parse_channel ~filename:path ?features)

module Recover = struct
  type parsed = {
    expr : Ast.expr;
    comments : Ast.comment list;
    errors : Syntax_error.t list;
  }

  (* At an unexpected token, the parser goes back to the state before it and
     tries to insert a few tokens of no width after which the token fits,
     such as the ERROR of [1 + ;] or the [)] of [(a ;]. If none fits, it
     drops the token and tries the next one. At the end of the input, it
     inserts tokens until the expression is complete. Checkpoints are
     persistent, so a failed attempt leaves nothing to undo. *)

  let rec step = function
    | I.InputNeeded _ as checkpoint -> `Input_needed checkpoint
    | (I.Shifting _ | I.AboutToReduce _) as checkpoint ->
        step (I.resume checkpoint)
    | I.HandlingError _ | I.Rejected -> `Error
    | I.Accepted expr -> `Accepted expr

  (* The checkpoint after [token] when the parser takes it. *)
  let feed checkpoint token =
    match step (I.offer checkpoint token) with
    | `Input_needed checkpoint -> Some checkpoint
    | `Error | `Accepted _ -> None

  (* The tokens to insert before an unexpected one. Inserting a quote or an
     end of path is left to the lexer, which would read the rest of the input
     in another mode than the parser. ERROR comes first, as a missing
     expression is the most common cause. *)
  let insertable =
    Tokens.[ ERROR; SEMI; RPAREN; RBRACKET; RBRACE; IN; THEN; ELSE ]

  (* At the end of the input, the lexer has nothing left to read, so strings
     and paths can be closed too. Closing tokens and keywords come first, so
     that the insertions finish the open constructs. Quotes and [{] come
     late, as they can also open one. *)
  let insertable_at_end =
    Tokens.
      [
        SEMI;
        RPAREN;
        RBRACKET;
        RBRACE;
        PATH_END;
        IN;
        THEN;
        ELSE;
        COLON;
        ASSIGN;
        ELLIPSIS;
        DQUOTE;
        IND_STRING_CLOSE;
        LBRACE;
        ERROR;
      ]

  (* The checkpoint after the shortest run of at most [depth] tokens from
     [candidates] after which [token] fits, preferring earlier candidates. *)
  let repair ~candidates ~depth checkpoint (token, start, _) =
    let fits checkpoint = I.acceptable checkpoint token start in
    let rec search depth frontier =
      if depth = 0 || frontier = [] then None
      else
        let next =
          List.concat_map
            (fun checkpoint ->
              List.filter_map
                (fun inserted -> feed checkpoint (inserted, start, start))
                candidates)
            frontier
        in
        match List.find_opt fits next with
        | Some _ as found -> found
        | None -> search (depth - 1) next
    in
    search depth [ checkpoint ]

  (* Searching deeper than this would try too many runs of tokens. *)
  let max_repair = 3

  (* How many tokens [complete] inserts one by one before it gives up on
     the innermost construct. *)
  let max_steps = 100

  (* Completes the expression before [eof]. When no short run of tokens does,
     it inserts the first token that fits and tries again. The order of
     [insertable_at_end] makes that close the open constructs one by one,
     but nothing proves it, so after [steps] tokens it drops the innermost
     construct instead: from the bottom of the stack, an ERROR completes the
     expression. *)
  let rec complete ~steps checkpoint ((_, start, _) as eof) =
    match
      repair ~candidates:insertable_at_end ~depth:max_repair checkpoint eof
    with
    | Some checkpoint -> checkpoint
    | None -> (
        let next =
          if steps = 0 then None
          else
            List.find_map
              (fun inserted -> feed checkpoint (inserted, start, start))
              insertable_at_end
        in
        match (next, checkpoint) with
        | Some next, _ -> complete ~steps:(steps - 1) next eof
        | None, I.InputNeeded env -> (
            match I.pop env with
            | Some env -> complete ~steps:0 (I.input_needed env) eof
            | None -> assert false)
        | None, _ -> assert false)

  (* As in Bison, an error is reported only when the parser has taken a few
     tokens since the previous one, as the tokens right after an error often
     fail because of it. *)
  let quiet_tokens = 3

  let recover ~features lexer checkpoint =
    let errors = ref [] in
    (* The tokens taken since the last error, or [None] before the first. *)
    let taken = ref None in
    let rec loop checkpoint ((token, start, stop) as t) =
      match step (I.offer checkpoint t) with
      | `Accepted expr -> expr
      | `Input_needed next ->
          taken := Option.map succ !taken;
          loop next (Lexer.token lexer)
      | `Error -> (
          let at_end = token = Tokens.EOF in
          let report =
            match !taken with None -> true | Some n -> n >= quiet_tokens
          in
          (* An unterminated string or comment was already reported where it
             starts, and it is why the input ends too early. *)
          if report && not (at_end && Lexer.truncated lexer) then begin
            let kind =
              Syntax_error.Unexpected_token
                {
                  token = Lexer.describe token;
                  expected = expected ~features checkpoint start;
                }
            in
            errors :=
              { Syntax_error.kind; loc = Location.of_positions (start, stop) }
              :: !errors
          end;
          taken := Some 0;
          if at_end then loop (complete ~steps:max_steps checkpoint t) t
          else
            match
              repair ~candidates:insertable ~depth:(max_repair - 1) checkpoint t
            with
            | Some checkpoint -> loop checkpoint t
            | None -> loop checkpoint (Lexer.token lexer))
    in
    let initial =
      match step checkpoint with
      | `Input_needed checkpoint -> checkpoint
      | `Error | `Accepted _ -> assert false
    in
    let expr = loop initial (Lexer.token lexer) in
    (expr, List.rev !errors)

  let by_location (a : Syntax_error.t) (b : Syntax_error.t) =
    compare a.loc.start.pos_cnum b.loc.start.pos_cnum

  let parse_string ?(filename = "") ?(features = []) source =
    let buf = Sedlexing.Latin1.from_string source in
    Sedlexing.set_filename buf filename;
    let lexer = Lexer.create ~features ~recover:true buf in
    let start, _ = Sedlexing.lexing_positions buf in
    let expr, errors =
      recover ~features lexer (Parser.Incremental.main start)
    in
    {
      expr;
      comments = Lexer.comments lexer;
      errors = List.stable_sort by_location (Lexer.errors lexer @ errors);
    }

  let parse_channel ?filename ?features ic =
    parse_string ?filename ?features (In_channel.input_all ic)

  let parse_file ?features path =
    In_channel.with_open_bin path (parse_channel ~filename:path ?features)
end
