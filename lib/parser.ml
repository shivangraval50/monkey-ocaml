(** The parser turns the flat token stream into an {!Ast.program}.

    Two techniques meet here:

    - {b Recursive descent} for statements: one function per statement form
      ([let], [return], expression-statement).
    - {b Pratt parsing} (top-down operator precedence) for expressions: each
      token may have a {e prefix} parse function (for when it begins an
      expression) and an {e infix} parse function (for when it appears between
      operands), and each infix operator has a binding power. This is the
      cleanest known way to get operator precedence and associativity right, and
      it is dramatically simpler than encoding the same grammar as a deep stack
      of recursive-descent functions. *)

type precedence =
  | Lowest
  | Equals  (** == *)
  | Less_greater  (** > or < *)
  | Sum  (** + *)
  | Product  (** * *)
  | Prefix  (** -x or !x *)
  | Call  (** myFunction(x) *)
  | Index  (** array[index] *)

let prec_level = function
  | Lowest -> 0
  | Equals -> 1
  | Less_greater -> 2
  | Sum -> 3
  | Product -> 4
  | Prefix -> 5
  | Call -> 6
  | Index -> 7

(** Binding power of an infix token. Tokens not listed bind at [Lowest], which
    stops the Pratt loop. *)
let token_precedence (k : Token.kind) : precedence =
  match k with
  | Token.Eq | Token.Not_eq -> Equals
  | Token.Lt | Token.Gt -> Less_greater
  | Token.Plus | Token.Minus -> Sum
  | Token.Slash | Token.Asterisk -> Product
  | Token.Lparen -> Call
  | Token.Lbracket -> Index
  | _ -> Lowest

type t = {
  lexer : Lexer.t;
  mutable cur : Token.t;
  mutable peek : Token.t;
  mutable errors : string list;
}

let next_token (p : t) : unit =
  p.cur <- p.peek;
  p.peek <- Lexer.next_token p.lexer

let create (input : string) : t =
  let lexer = Lexer.create input in
  let p =
    {
      lexer;
      cur = Token.make Token.Eof 0 0;
      peek = Token.make Token.Eof 0 0;
      errors = [];
    }
  in
  (* Prime [cur] and [peek]. *)
  next_token p;
  next_token p;
  p

let pos_of (t : Token.t) : Ast.node_pos = { line = t.line; column = t.column }

let add_error (p : t) (msg : string) : unit =
  let t = p.cur in
  p.errors <-
    Printf.sprintf "[%d:%d] %s" t.Token.line t.Token.column msg :: p.errors

let cur_is (p : t) (k : Token.kind) : bool = Token.equal_kind p.cur.kind k
let peek_is (p : t) (k : Token.kind) : bool = Token.equal_kind p.peek.kind k

(** Assert the next token is [k] and advance onto it; otherwise record an error.
    This "expect_peek" idiom is the backbone of recursive descent. *)
let expect_peek (p : t) (k : Token.kind) : bool =
  if peek_is p k then (
    next_token p;
    true)
  else (
    add_error p
      (Printf.sprintf "expected next token to be %s, got %s instead"
         (Token.kind_to_string k)
         (Token.kind_to_string p.peek.kind));
    false)

exception Parse_error of string

(* ------------------------------------------------------------------ *)
(* Expression parsing (Pratt)                                           *)
(* ------------------------------------------------------------------ *)

let rec parse_expression (p : t) (prec : precedence) : Ast.expression =
  let left = parse_prefix p in
  parse_infix_loop p prec left

(** The Pratt loop: keep folding infix operators into [left] as long as the
    next operator binds more tightly than the current precedence context. This
    single comparison is what encodes both precedence and left-associativity. *)
and parse_infix_loop (p : t) (prec : precedence) (left : Ast.expression) :
    Ast.expression =
  if peek_is p Token.Semicolon then left
  else if prec_level prec < prec_level (token_precedence p.peek.kind) then (
    let left' =
      match p.peek.kind with
      | Token.Plus | Token.Minus | Token.Slash | Token.Asterisk | Token.Eq
      | Token.Not_eq | Token.Lt | Token.Gt ->
          next_token p;
          parse_infix_expression p left
      | Token.Lparen ->
          next_token p;
          parse_call_expression p left
      | Token.Lbracket ->
          next_token p;
          parse_index_expression p left
      | _ -> left
    in
    parse_infix_loop p prec left')
  else left

and parse_prefix (p : t) : Ast.expression =
  let pos = pos_of p.cur in
  match p.cur.kind with
  | Token.Ident name -> Ast.Identifier { name; pos }
  | Token.Int value -> Ast.Integer { value; pos }
  | Token.String value -> Ast.String_lit { value; pos }
  | Token.True -> Ast.Boolean { value = true; pos }
  | Token.False -> Ast.Boolean { value = false; pos }
  | Token.Bang | Token.Minus ->
      let op = Token.kind_to_string p.cur.kind in
      next_token p;
      let right = parse_expression p Prefix in
      Ast.Prefix { op; right; pos }
  | Token.Lparen ->
      next_token p;
      let exp = parse_expression p Lowest in
      if not (expect_peek p Token.Rparen) then
        raise (Parse_error "expected ) after grouped expression");
      exp
  | Token.If -> parse_if_expression p
  | Token.Function -> parse_function_literal p
  | Token.Lbracket ->
      let elements = parse_expression_list p Token.Rbracket in
      Ast.Array_lit { elements; pos }
  | Token.Lbrace -> parse_hash_literal p
  | k ->
      add_error p
        (Printf.sprintf "no prefix parse function for %s"
           (Token.kind_to_string k));
      raise (Parse_error "no prefix parse function")

and parse_infix_expression (p : t) (left : Ast.expression) : Ast.expression =
  let op = Token.kind_to_string p.cur.kind in
  let pos = pos_of p.cur in
  let prec = token_precedence p.cur.kind in
  next_token p;
  let right = parse_expression p prec in
  Ast.Infix { left; op; right; pos }

and parse_call_expression (p : t) (fn : Ast.expression) : Ast.expression =
  let pos = pos_of p.cur in
  let args = parse_expression_list p Token.Rparen in
  Ast.Call { fn; args; pos }

and parse_index_expression (p : t) (left : Ast.expression) : Ast.expression =
  let pos = pos_of p.cur in
  next_token p;
  let index = parse_expression p Lowest in
  if not (expect_peek p Token.Rbracket) then
    raise (Parse_error "expected ] after index expression");
  Ast.Index { left; index; pos }

(** Parse a comma-separated list terminated by [closer]. Used for call args and
    array literals. *)
and parse_expression_list (p : t) (closer : Token.kind) : Ast.expression list =
  if peek_is p closer then (
    next_token p;
    [])
  else (
    next_token p;
    let first = parse_expression p Lowest in
    let rec loop acc =
      if peek_is p Token.Comma then (
        next_token p;
        next_token p;
        let e = parse_expression p Lowest in
        loop (e :: acc))
      else List.rev acc
    in
    let elements = loop [ first ] in
    if not (expect_peek p closer) then
      raise (Parse_error "expected list closer");
    elements)

and parse_if_expression (p : t) : Ast.expression =
  let pos = pos_of p.cur in
  if not (expect_peek p Token.Lparen) then
    raise (Parse_error "expected ( after if");
  next_token p;
  let condition = parse_expression p Lowest in
  if not (expect_peek p Token.Rparen) then
    raise (Parse_error "expected ) after if condition");
  if not (expect_peek p Token.Lbrace) then
    raise (Parse_error "expected { to begin consequence");
  let consequence = parse_block_statement p in
  let alternative =
    if peek_is p Token.Else then (
      next_token p;
      if not (expect_peek p Token.Lbrace) then
        raise (Parse_error "expected { to begin alternative");
      Some (parse_block_statement p))
    else None
  in
  Ast.If { condition; consequence; alternative; pos }

and parse_function_literal (p : t) : Ast.expression =
  let pos = pos_of p.cur in
  if not (expect_peek p Token.Lparen) then
    raise (Parse_error "expected ( after fn");
  let params = parse_function_params p in
  if not (expect_peek p Token.Lbrace) then
    raise (Parse_error "expected { to begin function body");
  let body = parse_block_statement p in
  Ast.Function_lit { params; body; pos }

and parse_function_params (p : t) : string list =
  if peek_is p Token.Rparen then (
    next_token p;
    [])
  else (
    next_token p;
    let name_of () =
      match p.cur.kind with
      | Token.Ident n -> n
      | _ ->
          add_error p "expected parameter name";
          raise (Parse_error "expected parameter name")
    in
    let rec loop acc =
      if peek_is p Token.Comma then (
        next_token p;
        next_token p;
        loop (name_of () :: acc))
      else List.rev acc
    in
    let params = loop [ name_of () ] in
    if not (expect_peek p Token.Rparen) then
      raise (Parse_error "expected ) after parameters");
    params)

and parse_hash_literal (p : t) : Ast.expression =
  let pos = pos_of p.cur in
  let pairs = ref [] in
  while not (peek_is p Token.Rbrace) do
    next_token p;
    let key = parse_expression p Lowest in
    if not (expect_peek p Token.Colon) then
      raise (Parse_error "expected : in hash literal");
    next_token p;
    let value = parse_expression p Lowest in
    pairs := (key, value) :: !pairs;
    if (not (peek_is p Token.Rbrace)) && not (expect_peek p Token.Comma) then
      raise (Parse_error "expected , or } in hash literal")
  done;
  if not (expect_peek p Token.Rbrace) then
    raise (Parse_error "expected } to close hash literal");
  Ast.Hash_lit { pairs = List.rev !pairs; pos }

(* ------------------------------------------------------------------ *)
(* Statement parsing (recursive descent)                                *)
(* ------------------------------------------------------------------ *)

and parse_block_statement (p : t) : Ast.block =
  (* [cur] is on the opening brace; advance past it. *)
  next_token p;
  let rec loop acc =
    if cur_is p Token.Rbrace || cur_is p Token.Eof then List.rev acc
    else
      let acc =
        match parse_statement p with Some s -> s :: acc | None -> acc
      in
      next_token p;
      loop acc
  in
  loop []

and parse_statement (p : t) : Ast.statement option =
  try
    match p.cur.kind with
    | Token.Let -> parse_let_statement p
    | Token.Return -> parse_return_statement p
    | _ -> parse_expression_statement p
  with Parse_error _ ->
    (* Skip to the next semicolon to attempt recovery; the error is already
       recorded in [p.errors]. *)
    while (not (cur_is p Token.Semicolon)) && not (cur_is p Token.Eof) do
      next_token p
    done;
    None

and parse_let_statement (p : t) : Ast.statement option =
  let pos = pos_of p.cur in
  match p.peek.kind with
  | Token.Ident name ->
      next_token p;
      if not (expect_peek p Token.Assign) then None
      else (
        next_token p;
        let value = parse_expression p Lowest in
        if peek_is p Token.Semicolon then next_token p;
        Some (Ast.Let { name; value; pos }))
  | _ ->
      add_error p "expected identifier after let";
      None

and parse_return_statement (p : t) : Ast.statement option =
  let pos = pos_of p.cur in
  next_token p;
  let value = parse_expression p Lowest in
  if peek_is p Token.Semicolon then next_token p;
  Some (Ast.Return { value; pos })

and parse_expression_statement (p : t) : Ast.statement option =
  let pos = pos_of p.cur in
  let expr = parse_expression p Lowest in
  if peek_is p Token.Semicolon then next_token p;
  Some (Ast.Expression_stmt { expr; pos })

(* ------------------------------------------------------------------ *)
(* Entry point                                                          *)
(* ------------------------------------------------------------------ *)

let parse_program (p : t) : (Ast.program, string list) result =
  let rec loop acc =
    if cur_is p Token.Eof then List.rev acc
    else
      let acc =
        match parse_statement p with Some s -> s :: acc | None -> acc
      in
      next_token p;
      loop acc
  in
  let program = loop [] in
  if p.errors = [] then Ok program else Error (List.rev p.errors)

(** Convenience wrapper for callers that just want the AST or a raised error. *)
let parse (input : string) : (Ast.program, string list) result =
  parse_program (create input)

let%expect_test "let statements" =
  (match parse "let x = 5; let y = 10; let foobar = 838383;" with
   | Ok prog -> print_string (Ast.string_of_program prog)
   | Error errs -> List.iter print_endline errs);
  [%expect {|
    let x = 5;
    let y = 10;
    let foobar = 838383; |}]

let%expect_test "operator precedence: arithmetic" =
  let cases =
    [ "-a * b"; "a + b * c"; "a + b / c"; "2 + 3 * 4"; "1 + 2 + 3" ]
  in
  List.iter
    (fun src ->
      match parse src with
      | Ok prog -> Printf.printf "%s => %s\n" src (Ast.string_of_program prog)
      | Error errs -> List.iter print_endline errs)
    cases;
  [%expect
    {|
    -a * b => ((-a) * b)
    a + b * c => (a + (b * c))
    a + b / c => (a + (b / c))
    2 + 3 * 4 => (2 + (3 * 4))
    1 + 2 + 3 => ((1 + 2) + 3) |}]

let%expect_test "operator precedence: comparison and grouping" =
  let cases =
    [ "3 > 5 == false"; "(5 + 5) * 2"; "2 / (5 + 5)"; "!(true == true)" ]
  in
  List.iter
    (fun src ->
      match parse src with
      | Ok prog -> Printf.printf "%s => %s\n" src (Ast.string_of_program prog)
      | Error errs -> List.iter print_endline errs)
    cases;
  [%expect
    {|
    3 > 5 == false => ((3 > 5) == false)
    (5 + 5) * 2 => ((5 + 5) * 2)
    2 / (5 + 5) => (2 / (5 + 5))
    !(true == true) => (!(true == true)) |}]

let%expect_test "if expression" =
  (match parse "if (x < y) { x } else { y }" with
   | Ok prog -> print_string (Ast.string_of_program prog)
   | Error errs -> List.iter print_endline errs);
  [%expect {| if (x < y) { x } else { y } |}]

let%expect_test "function literal and call" =
  (match parse "let add = fn(x, y) { x + y; }; add(1, 2 * 3);" with
   | Ok prog -> print_string (Ast.string_of_program prog)
   | Error errs -> List.iter print_endline errs);
  [%expect {|
    let add = fn(x, y) { (x + y) };
    add(1, (2 * 3)) |}]

let%expect_test "call and index precedence" =
  let cases =
    [ "a + add(b * c) + d"; "a * [1, 2, 3][b * c] * d"; "add(a * b[2], b[1])" ]
  in
  List.iter
    (fun src ->
      match parse src with
      | Ok prog -> Printf.printf "%s\n" (Ast.string_of_program prog)
      | Error errs -> List.iter print_endline errs)
    cases;
  [%expect
    {|
    ((a + add((b * c))) + d)
    ((a * ([1, 2, 3][(b * c)])) * d)
    add((a * (b[2])), (b[1])) |}]
