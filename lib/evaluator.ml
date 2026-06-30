(** The tree-walking evaluator: the engine.

    It walks the {!Ast} and computes {!Object.t} values, carrying an
    {!Environment.t} that maps names to values. Errors and [return] values are
    represented as ordinary objects ([Object.Error] and [Object.Return_value])
    and propagated outward by short-circuiting wherever a sequence of evaluations
    happens — this keeps control flow explicit and easy to reason about, instead
    of relying on OCaml exceptions for language-level control flow.

    The single richest concept here is the closure: evaluating a function
    literal captures the {e current} environment into the {!Object.Function}, and
    applying that function later runs its body in a fresh scope enclosed by that
    captured environment. *)

(* Shared singletons for the two boolean values and null, so equality on
   booleans can be pointer-cheap and allocation is avoided in the hot path. *)
let const_true = Object.Boolean true
let const_false = Object.Boolean false
let const_null = Object.Null

let bool_obj (b : bool) : Object.t = if b then const_true else const_false

let is_error (o : Object.t) : bool =
  match o with Object.Error _ -> true | _ -> false

let err fmt = Printf.ksprintf (fun s -> Object.Error s) fmt

let rec eval_program (stmts : Ast.statement list) (env : Environment.t) :
    Object.t =
  let rec loop result = function
    | [] -> result
    | stmt :: rest -> (
        let result = eval_statement stmt env in
        match result with
        (* A bare return at the top level unwraps to its inner value; an error
           halts evaluation immediately. *)
        | Object.Return_value v -> v
        | Object.Error _ -> result
        | _ -> loop result rest)
  in
  loop const_null stmts

and eval_block (stmts : Ast.statement list) (env : Environment.t) : Object.t =
  let rec loop result = function
    | [] -> result
    | stmt :: rest -> (
        let result = eval_statement stmt env in
        match result with
        (* Inside a block we do NOT unwrap Return_value — we propagate it intact
           so an outer function application can unwrap it. This is what lets
           [return] jump out of nested blocks. *)
        | Object.Return_value _ | Object.Error _ -> result
        | _ -> loop result rest)
  in
  loop const_null stmts

and eval_statement (stmt : Ast.statement) (env : Environment.t) : Object.t =
  match stmt with
  | Ast.Expression_stmt { expr; _ } -> eval_expression expr env
  | Ast.Return { value; _ } ->
      let v = eval_expression value env in
      if is_error v then v else Object.Return_value v
  | Ast.Let { name; value; _ } ->
      let v = eval_expression value env in
      if is_error v then v
      else (
        Environment.set env name v;
        const_null)

and eval_expression (expr : Ast.expression) (env : Environment.t) : Object.t =
  match expr with
  | Ast.Integer { value; _ } -> Object.Integer value
  | Ast.Boolean { value; _ } -> bool_obj value
  | Ast.String_lit { value; _ } -> Object.String value
  | Ast.Identifier { name; pos } -> eval_identifier name pos env
  | Ast.Prefix { op; right; _ } ->
      let r = eval_expression right env in
      if is_error r then r else eval_prefix op r
  | Ast.Infix { left; op; right; _ } ->
      let l = eval_expression left env in
      if is_error l then l
      else
        let r = eval_expression right env in
        if is_error r then r else eval_infix op l r
  | Ast.If { condition; consequence; alternative; _ } ->
      eval_if condition consequence alternative env
  | Ast.Function_lit { params; body; _ } ->
      (* Capture the current environment: this is the closure. *)
      Object.Function { params; body; env }
  | Ast.Call { fn; args; _ } -> eval_call fn args env
  | Ast.Array_lit { elements; _ } -> (
      match eval_expressions elements env with
      | Error e -> e
      | Ok vs -> Object.Array (Array.of_list vs))
  | Ast.Hash_lit { pairs; _ } -> eval_hash pairs env
  | Ast.Index { left; index; _ } ->
      let l = eval_expression left env in
      if is_error l then l
      else
        let i = eval_expression index env in
        if is_error i then i else eval_index l i

and eval_identifier (name : string) (pos : Ast.node_pos)
    (env : Environment.t) : Object.t =
  match Environment.get env name with
  | Some v -> v
  | None -> (
      match Builtins.lookup name with
      | Some b -> b
      | None ->
          err "[%d:%d] identifier not found: %s" pos.line pos.column name)

and eval_prefix (op : string) (right : Object.t) : Object.t =
  match op with
  | "!" -> bool_obj (not (Object.is_truthy right))
  | "-" -> (
      match right with
      | Object.Integer n -> Object.Integer (-n)
      | _ -> err "unknown operator: -%s" (Object.type_name right))
  | _ -> err "unknown operator: %s%s" op (Object.type_name right)

and eval_infix (op : string) (left : Object.t) (right : Object.t) : Object.t =
  match (left, right) with
  | Object.Integer a, Object.Integer b -> eval_integer_infix op a b
  | Object.String a, Object.String b -> eval_string_infix op a b
  | _ -> (
      match op with
      (* Boolean and reference equality: only after the integer/string cases,
         which means [==] on two integers compares values, as intended. *)
      | "==" -> bool_obj (Object.inspect left = Object.inspect right
                          && Object.type_name left = Object.type_name right)
      | "!=" -> bool_obj (not (Object.inspect left = Object.inspect right
                                && Object.type_name left = Object.type_name right))
      | _ when Object.type_name left <> Object.type_name right ->
          err "type mismatch: %s %s %s" (Object.type_name left) op
            (Object.type_name right)
      | _ ->
          err "unknown operator: %s %s %s" (Object.type_name left) op
            (Object.type_name right))

and eval_integer_infix (op : string) (a : int) (b : int) : Object.t =
  match op with
  | "+" -> Object.Integer (a + b)
  | "-" -> Object.Integer (a - b)
  | "*" -> Object.Integer (a * b)
  | "/" ->
      if b = 0 then err "division by zero" else Object.Integer (a / b)
  | "<" -> bool_obj (a < b)
  | ">" -> bool_obj (a > b)
  | "==" -> bool_obj (a = b)
  | "!=" -> bool_obj (a <> b)
  | _ -> err "unknown operator: INTEGER %s INTEGER" op

and eval_string_infix (op : string) (a : string) (b : string) : Object.t =
  match op with
  | "+" -> Object.String (a ^ b)
  | "==" -> bool_obj (String.equal a b)
  | "!=" -> bool_obj (not (String.equal a b))
  | _ -> err "unknown operator: STRING %s STRING" op

and eval_if (condition : Ast.expression) (consequence : Ast.block)
    (alternative : Ast.block option) (env : Environment.t) : Object.t =
  let cond = eval_expression condition env in
  if is_error cond then cond
  else if Object.is_truthy cond then eval_block consequence env
  else
    match alternative with
    | Some alt -> eval_block alt env
    | None -> const_null

(** Evaluate a list of expressions left-to-right, short-circuiting on the first
    error. Used for call arguments and array elements. *)
and eval_expressions (exprs : Ast.expression list) (env : Environment.t) :
    (Object.t list, Object.t) result =
  let rec loop acc = function
    | [] -> Ok (List.rev acc)
    | e :: rest ->
        let v = eval_expression e env in
        if is_error v then Error v else loop (v :: acc) rest
  in
  loop [] exprs

and eval_call (fn_expr : Ast.expression) (args : Ast.expression list)
    (env : Environment.t) : Object.t =
  let fn = eval_expression fn_expr env in
  if is_error fn then fn
  else
    match eval_expressions args env with
    | Error e -> e
    | Ok arg_vals -> apply_function fn arg_vals

and apply_function (fn : Object.t) (args : Object.t list) : Object.t =
  match fn with
  | Object.Function { params; body; env } ->
      if List.length params <> List.length args then
        err "wrong number of arguments: expected %d, got %d"
          (List.length params) (List.length args)
      else
        (* Fresh scope enclosed by the CLOSURE's environment, not the caller's:
           this is lexical scope in action. *)
        let call_env = Environment.enclosed env in
        List.iter2
          (fun name value -> Environment.set call_env name value)
          params args;
        let result = eval_block body call_env in
        (* Unwrap a Return_value here: it should not leak past the function
           boundary as a Return_value. *)
        (match result with Object.Return_value v -> v | other -> other)
  | Object.Builtin { fn; _ } -> fn args
  | _ -> err "not a function: %s" (Object.type_name fn)

and eval_hash (pairs : (Ast.expression * Ast.expression) list)
    (env : Environment.t) : Object.t =
  let tbl : (Object.hash_key, Object.hash_pair) Hashtbl.t =
    Hashtbl.create (List.length pairs)
  in
  let rec loop = function
    | [] -> Object.Hash tbl
    | (k_expr, v_expr) :: rest -> (
        let key = eval_expression k_expr env in
        if is_error key then key
        else
          match Object.hash_key_of key with
          | Error msg -> Object.Error msg
          | Ok hk ->
              let value = eval_expression v_expr env in
              if is_error value then value
              else (
                Hashtbl.replace tbl hk { Object.key; value };
                loop rest))
  in
  loop pairs

and eval_index (left : Object.t) (index : Object.t) : Object.t =
  match (left, index) with
  | Object.Array a, Object.Integer i ->
      if i < 0 || i >= Array.length a then const_null else a.(i)
  | Object.Hash tbl, _ -> (
      match Object.hash_key_of index with
      | Error msg -> Object.Error msg
      | Ok hk -> (
          match Hashtbl.find_opt tbl hk with
          | Some { value; _ } -> value
          | None -> const_null))
  | _ -> err "index operator not supported: %s" (Object.type_name left)

(** Top-level entry: parse-then-eval is done by callers; this evaluates an
    already-parsed program in a fresh or supplied environment. *)
let run (program : Ast.program) (env : Environment.t) : Object.t =
  eval_program program env

let%expect_test "integer arithmetic" =
  let eval src =
    match Parser.parse src with
    | Ok prog -> Object.inspect (run prog (Environment.create ()))
    | Error errs -> String.concat "; " errs
  in
  List.iter
    (fun src -> Printf.printf "%s => %s\n" src (eval src))
    [ "5"; "10 + 5"; "2 * 3 + 4"; "(2 + 3) * 4"; "-5 + 10"; "50 / 2 * 2 + 10" ];
  [%expect
    {|
    5 => 5
    10 + 5 => 15
    2 * 3 + 4 => 10
    (2 + 3) * 4 => 20
    -5 + 10 => 5
    50 / 2 * 2 + 10 => 60 |}]

let%expect_test "closures capture their environment" =
  let src =
    {|
    let newAdder = fn(x) { fn(y) { x + y } };
    let addTwo = newAdder(2);
    addTwo(3);
  |}
  in
  (match Parser.parse src with
   | Ok prog -> print_string (Object.inspect (run prog (Environment.create ())))
   | Error errs -> List.iter print_endline errs);
  [%expect {| 5 |}]

let%expect_test "recursion via the environment" =
  let src =
    {|
    let fib = fn(n) { if (n < 2) { n } else { fib(n - 1) + fib(n - 2) } };
    fib(10);
  |}
  in
  (match Parser.parse src with
   | Ok prog -> print_string (Object.inspect (run prog (Environment.create ())))
   | Error errs -> List.iter print_endline errs);
  [%expect {| 55 |}]

let%expect_test "string concatenation and builtins" =
  let src = {|let s = "hello" + " " + "world"; len(s)|} in
  (match Parser.parse src with
   | Ok prog -> print_string (Object.inspect (run prog (Environment.create ())))
   | Error errs -> List.iter print_endline errs);
  [%expect {| 11 |}]

let%expect_test "arrays, indexing, higher-order map" =
  let src =
    {|
    let map = fn(arr, f) {
      let iter = fn(arr, acc) {
        if (len(arr) == 0) { acc }
        else { iter(rest(arr), push(acc, f(first(arr)))) }
      };
      iter(arr, []);
    };
    let double = fn(x) { x * 2 };
    map([1, 2, 3, 4], double);
  |}
  in
  (match Parser.parse src with
   | Ok prog -> print_string (Object.inspect (run prog (Environment.create ())))
   | Error errs -> List.iter print_endline errs);
  [%expect {| [2, 4, 6, 8] |}]

let%expect_test "runtime errors are reported, not raised" =
  let eval src =
    match Parser.parse src with
    | Ok prog -> Object.inspect (run prog (Environment.create ()))
    | Error errs -> String.concat "; " errs
  in
  List.iter
    (fun src -> Printf.printf "%s => %s\n" src (eval src))
    [ "5 + true"; "foobar"; {|"a" - "b"|}; "10 / 0" ];
  [%expect
    {|
    5 + true => ERROR: type mismatch: INTEGER + BOOLEAN
    foobar => ERROR: [1:1] identifier not found: foobar
    "a" - "b" => ERROR: unknown operator: STRING - STRING
    10 / 0 => ERROR: division by zero |}]
