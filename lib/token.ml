(** Tokens are the meaningful atoms the lexer produces from raw source text.
    Each carries enough information for the parser to build the AST, and we
    track source position on every token so error messages can point at a
    precise line and column. *)

type kind =
  (* Special *)
  | Illegal of string  (** a character we could not tokenize *)
  | Eof  (** end of input *)
  (* Identifiers and literals *)
  | Ident of string
  | Int of int
  | String of string
  (* Operators *)
  | Assign
  | Plus
  | Minus
  | Bang
  | Asterisk
  | Slash
  | Lt
  | Gt
  | Eq
  | Not_eq
  (* Delimiters *)
  | Comma
  | Semicolon
  | Colon
  | Lparen
  | Rparen
  | Lbrace
  | Rbrace
  | Lbracket
  | Rbracket
  (* Keywords *)
  | Function
  | Let
  | True
  | False
  | If
  | Else
  | Return

type t = {
  kind : kind;
  line : int;
  column : int;
}

let make kind line column = { kind; line; column }

(** Structural equality on token kinds. Hand-written rather than derived so the
    library has no ppx_deriving dependency; the test suite relies on this to
    compare expected vs. actual token streams. *)
let equal_kind (a : kind) (b : kind) : bool =
  match (a, b) with
  | Illegal x, Illegal y -> String.equal x y
  | Ident x, Ident y -> String.equal x y
  | Int x, Int y -> Int.equal x y
  | String x, String y -> String.equal x y
  | Eof, Eof
  | Assign, Assign
  | Plus, Plus
  | Minus, Minus
  | Bang, Bang
  | Asterisk, Asterisk
  | Slash, Slash
  | Lt, Lt
  | Gt, Gt
  | Eq, Eq
  | Not_eq, Not_eq
  | Comma, Comma
  | Semicolon, Semicolon
  | Colon, Colon
  | Lparen, Lparen
  | Rparen, Rparen
  | Lbrace, Lbrace
  | Rbrace, Rbrace
  | Lbracket, Lbracket
  | Rbracket, Rbracket
  | Function, Function
  | Let, Let
  | True, True
  | False, False
  | If, If
  | Else, Else
  | Return, Return ->
      true
  | _ -> false

(** Resolve an identifier-shaped lexeme to either a keyword token or a plain
    identifier. Keyword lookup lives here so the lexer stays a simple scanner. *)
let lookup_ident (s : string) : kind =
  match s with
  | "fn" -> Function
  | "let" -> Let
  | "true" -> True
  | "false" -> False
  | "if" -> If
  | "else" -> Else
  | "return" -> Return
  | _ -> Ident s

let kind_to_string (k : kind) : string =
  match k with
  | Illegal s -> Printf.sprintf "ILLEGAL(%s)" s
  | Eof -> "EOF"
  | Ident s -> Printf.sprintf "IDENT(%s)" s
  | Int n -> Printf.sprintf "INT(%d)" n
  | String s -> Printf.sprintf "STRING(%s)" s
  | Assign -> "="
  | Plus -> "+"
  | Minus -> "-"
  | Bang -> "!"
  | Asterisk -> "*"
  | Slash -> "/"
  | Lt -> "<"
  | Gt -> ">"
  | Eq -> "=="
  | Not_eq -> "!="
  | Comma -> ","
  | Semicolon -> ";"
  | Colon -> ":"
  | Lparen -> "("
  | Rparen -> ")"
  | Lbrace -> "{"
  | Rbrace -> "}"
  | Lbracket -> "["
  | Rbracket -> "]"
  | Function -> "fn"
  | Let -> "let"
  | True -> "true"
  | False -> "false"
  | If -> "if"
  | Else -> "else"
  | Return -> "return"

let to_string (t : t) : string =
  Printf.sprintf "%s @ %d:%d" (kind_to_string t.kind) t.line t.column
