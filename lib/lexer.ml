(** A hand-written lexer (scanner/tokenizer).

    It walks the source string one character at a time, grouping characters into
    {!Token.t} values. We deliberately hand-write it rather than using ocamllex:
    the point of the project is to demonstrate that the mechanics are understood,
    and a scanner is, at heart, a loop with a switch on the current character.

    Position tracking: every token records the line and column where it begins,
    so that the parser and later stages can produce error messages that point at
    a precise location in the user's source. *)

type t = {
  input : string;
  mutable pos : int;  (** index of [ch] in [input] *)
  mutable read_pos : int;  (** index of the next character to read *)
  mutable ch : char;  (** character currently under examination; '\000' = EOF *)
  mutable line : int;
  mutable column : int;
}

let null_char = '\000'

(** Advance one character, maintaining line/column counters. *)
let read_char (l : t) : unit =
  (if l.read_pos >= String.length l.input then l.ch <- null_char
   else l.ch <- l.input.[l.read_pos]);
  l.pos <- l.read_pos;
  l.read_pos <- l.read_pos + 1;
  if l.ch = '\n' then (
    l.line <- l.line + 1;
    l.column <- 0)
  else l.column <- l.column + 1

let create (input : string) : t =
  let l =
    { input; pos = 0; read_pos = 0; ch = null_char; line = 1; column = 0 }
  in
  read_char l;
  l

(** Look one character ahead without consuming it. Needed to distinguish
    single- from double-character operators such as [=] vs [==]. *)
let peek_char (l : t) : char =
  if l.read_pos >= String.length l.input then null_char
  else l.input.[l.read_pos]

let is_letter (c : char) : bool =
  (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c = '_'

let is_digit (c : char) : bool = c >= '0' && c <= '9'

let rec skip_whitespace (l : t) : unit =
  match l.ch with
  | ' ' | '\t' | '\n' | '\r' ->
      read_char l;
      skip_whitespace l
  | _ -> ()

(** Consume a run of characters satisfying [pred] and return it as a substring. *)
let read_while (l : t) (pred : char -> bool) : string =
  let start = l.pos in
  while pred l.ch do
    read_char l
  done;
  String.sub l.input start (l.pos - start)

let read_identifier (l : t) : string = read_while l is_letter
let read_number (l : t) : string = read_while l is_digit

(** Read a double-quoted string literal. Handles a small set of escape
    sequences and reports an unterminated string as an [Illegal] token. *)
let read_string (l : t) : Token.kind =
  let buf = Buffer.create 16 in
  let rec loop () =
    read_char l;
    match l.ch with
    | '"' -> Token.String (Buffer.contents buf)
    | c when c = null_char -> Token.Illegal "unterminated string"
    | '\\' -> (
        read_char l;
        match l.ch with
        | 'n' ->
            Buffer.add_char buf '\n';
            loop ()
        | 't' ->
            Buffer.add_char buf '\t';
            loop ()
        | '"' ->
            Buffer.add_char buf '"';
            loop ()
        | '\\' ->
            Buffer.add_char buf '\\';
            loop ()
        | c ->
            Buffer.add_char buf c;
            loop ())
    | c ->
        Buffer.add_char buf c;
        loop ()
  in
  loop ()

(** Produce the next token. This is the heart of the lexer: a switch on the
    current character. Identifiers, numbers and strings consume multiple
    characters; everything else is one or two characters. *)
let next_token (l : t) : Token.t =
  skip_whitespace l;
  let line = l.line and column = l.column in
  let tok kind = Token.make kind line column in
  match l.ch with
  | '=' ->
      if peek_char l = '=' then (
        read_char l;
        read_char l;
        tok Token.Eq)
      else (
        read_char l;
        tok Token.Assign)
  | '+' ->
      read_char l;
      tok Token.Plus
  | '-' ->
      read_char l;
      tok Token.Minus
  | '!' ->
      if peek_char l = '=' then (
        read_char l;
        read_char l;
        tok Token.Not_eq)
      else (
        read_char l;
        tok Token.Bang)
  | '*' ->
      read_char l;
      tok Token.Asterisk
  | '/' ->
      read_char l;
      tok Token.Slash
  | '<' ->
      read_char l;
      tok Token.Lt
  | '>' ->
      read_char l;
      tok Token.Gt
  | ',' ->
      read_char l;
      tok Token.Comma
  | ';' ->
      read_char l;
      tok Token.Semicolon
  | ':' ->
      read_char l;
      tok Token.Colon
  | '(' ->
      read_char l;
      tok Token.Lparen
  | ')' ->
      read_char l;
      tok Token.Rparen
  | '{' ->
      read_char l;
      tok Token.Lbrace
  | '}' ->
      read_char l;
      tok Token.Rbrace
  | '[' ->
      read_char l;
      tok Token.Lbracket
  | ']' ->
      read_char l;
      tok Token.Rbracket
  | '"' ->
      let s = read_string l in
      read_char l;
      tok s
  | c when c = null_char -> tok Token.Eof
  | c when is_letter c ->
      (* read_identifier advances past the identifier already, so we do not
         read_char again afterwards. *)
      let ident = read_identifier l in
      tok (Token.lookup_ident ident)
  | c when is_digit c ->
      let num = read_number l in
      tok (Token.Int (int_of_string num))
  | c ->
      read_char l;
      tok (Token.Illegal (String.make 1 c))

(** Convenience: fully tokenize a string into a list ending with [Eof]. Useful
    for tests and for the lexer-only mode of the CLI. *)
let tokenize (input : string) : Token.t list =
  let l = create input in
  let rec loop acc =
    let t = next_token l in
    match t.kind with
    | Token.Eof -> List.rev (t :: acc)
    | _ -> loop (t :: acc)
  in
  loop []

let%expect_test "single tokens and operators" =
  let toks = tokenize "=+(){},;" in
  List.iter (fun t -> print_string (Token.kind_to_string t.Token.kind ^ " ")) toks;
  [%expect {| = + ( ) { } , ; EOF |}]

let%expect_test "two-character operators" =
  let toks = tokenize "== != <= not really" in
  (* note: <= is not a token; it lexes as < then = *)
  List.iter (fun t -> print_string (Token.kind_to_string t.Token.kind ^ " ")) toks;
  [%expect {| == != < = IDENT(not) IDENT(really) EOF |}]

let%expect_test "let statement with function" =
  let src = {|let add = fn(x, y) { x + y; };|} in
  let toks = tokenize src in
  List.iter (fun t -> print_string (Token.kind_to_string t.Token.kind ^ " ")) toks;
  [%expect
    {| let IDENT(add) = fn ( IDENT(x) , IDENT(y) ) { IDENT(x) + IDENT(y) ; } ; EOF |}]

let%expect_test "string literal with escape" =
  let toks = tokenize {|"hello\nworld"|} in
  (match (List.hd toks).Token.kind with
   | Token.String s -> Printf.printf "%S" s
   | _ -> print_string "not a string");
  [%expect {| "hello\nworld" |}]

let%expect_test "position tracking across newlines" =
  let src = "let x =\n  5;" in
  let toks = tokenize src in
  List.iter (fun t -> Printf.printf "%s " (Token.to_string t)) toks;
  [%expect
    {| let @ 1:1 IDENT(x) @ 1:5 = @ 1:7 INT(5) @ 2:3 ; @ 2:4 EOF @ 2:5 |}]
