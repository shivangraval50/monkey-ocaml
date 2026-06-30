(** The abstract syntax tree.

    In OCaml the AST is "just a variant type", which is precisely why the
    language fits this task so well: pattern matching over these constructors is
    how every later stage (evaluator, type checker, compiler) is written.

    A Monkey program is a list of statements. Statements either bind names
    ([let]), return from a function ([return]), or wrap a bare expression. Almost
    everything interesting in Monkey is an expression, including [if] and
    function literals, which is what gives the language its functional flavour. *)

type node_pos = { line : int; column : int }

type expression =
  | Identifier of { name : string; pos : node_pos }
  | Integer of { value : int; pos : node_pos }
  | Boolean of { value : bool; pos : node_pos }
  | String_lit of { value : string; pos : node_pos }
  | Prefix of { op : string; right : expression; pos : node_pos }
      (** e.g. [-5], [!flag] *)
  | Infix of {
      left : expression;
      op : string;
      right : expression;
      pos : node_pos;
    }  (** e.g. [a + b], [x == y] *)
  | If of {
      condition : expression;
      consequence : block;
      alternative : block option;
      pos : node_pos;
    }
  | Function_lit of {
      params : string list;
      body : block;
      pos : node_pos;
    }
  | Call of {
      fn : expression;  (** an identifier or a function literal *)
      args : expression list;
      pos : node_pos;
    }
  | Array_lit of { elements : expression list; pos : node_pos }
  | Hash_lit of { pairs : (expression * expression) list; pos : node_pos }
  | Index of { left : expression; index : expression; pos : node_pos }
      (** e.g. [arr[0]], [hash["key"]] *)

and statement =
  | Let of { name : string; value : expression; pos : node_pos }
  | Return of { value : expression; pos : node_pos }
  | Expression_stmt of { expr : expression; pos : node_pos }

and block = statement list

type program = statement list

(* ------------------------------------------------------------------ *)
(* Position accessors                                                    *)
(* ------------------------------------------------------------------ *)

let expr_pos (e : expression) : node_pos =
  match e with
  | Identifier { pos; _ }
  | Integer { pos; _ }
  | Boolean { pos; _ }
  | String_lit { pos; _ }
  | Prefix { pos; _ }
  | Infix { pos; _ }
  | If { pos; _ }
  | Function_lit { pos; _ }
  | Call { pos; _ }
  | Array_lit { pos; _ }
  | Hash_lit { pos; _ }
  | Index { pos; _ } ->
      pos

let stmt_pos (s : statement) : node_pos =
  match s with
  | Let { pos; _ } | Return { pos; _ } | Expression_stmt { pos; _ } -> pos

(* ------------------------------------------------------------------ *)
(* Pretty-printing                                                      *)
(*                                                                      *)
(* A faithful unparser: printing then re-parsing should round-trip the   *)
(* program's structure. The test suite leans on this for round-trip      *)
(* tests, which catch precedence and associativity bugs in the parser.   *)
(* ------------------------------------------------------------------ *)

let rec string_of_expression (e : expression) : string =
  match e with
  | Identifier { name; _ } -> name
  | Integer { value; _ } -> string_of_int value
  | Boolean { value; _ } -> string_of_bool value
  | String_lit { value; _ } -> Printf.sprintf "%S" value
  | Prefix { op; right; _ } ->
      Printf.sprintf "(%s%s)" op (string_of_expression right)
  | Infix { left; op; right; _ } ->
      Printf.sprintf "(%s %s %s)" (string_of_expression left) op
        (string_of_expression right)
  | If { condition; consequence; alternative; _ } ->
      let base =
        Printf.sprintf "if %s %s"
          (string_of_expression condition)
          (string_of_block consequence)
      in
      (match alternative with
       | None -> base
       | Some alt -> Printf.sprintf "%s else %s" base (string_of_block alt))
  | Function_lit { params; body; _ } ->
      Printf.sprintf "fn(%s) %s" (String.concat ", " params)
        (string_of_block body)
  | Call { fn; args; _ } ->
      Printf.sprintf "%s(%s)" (string_of_expression fn)
        (String.concat ", " (List.map string_of_expression args))
  | Array_lit { elements; _ } ->
      Printf.sprintf "[%s]"
        (String.concat ", " (List.map string_of_expression elements))
  | Hash_lit { pairs; _ } ->
      let pair (k, v) =
        Printf.sprintf "%s: %s" (string_of_expression k)
          (string_of_expression v)
      in
      Printf.sprintf "{%s}" (String.concat ", " (List.map pair pairs))
  | Index { left; index; _ } ->
      Printf.sprintf "(%s[%s])" (string_of_expression left)
        (string_of_expression index)

and string_of_statement (s : statement) : string =
  match s with
  | Let { name; value; _ } ->
      Printf.sprintf "let %s = %s;" name (string_of_expression value)
  | Return { value; _ } ->
      Printf.sprintf "return %s;" (string_of_expression value)
  | Expression_stmt { expr; _ } -> string_of_expression expr

and string_of_block (b : block) : string =
  Printf.sprintf "{ %s }" (String.concat " " (List.map string_of_statement b))

let string_of_program (p : program) : string =
  String.concat "\n" (List.map string_of_statement p)
