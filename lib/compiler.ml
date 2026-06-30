(** The bytecode compiler.

    It walks the AST once and emits {!Code.instructions} plus a constant pool of
    {!Bytecode.vm_value}s. The interesting parts are:

    - {b Back-patching jumps}: when compiling an [if], we emit a jump with a
      placeholder target, compile the branch, then go back and patch the operand
      now that we know where the branch ends. This is the standard trick for
      forward jumps in a single pass.

    - {b Scopes}: compiling a function literal pushes a fresh instruction buffer
      and a nested symbol table; the body compiles into that buffer, which then
      becomes a [Compiled_function] constant. Free variables discovered during
      resolution are loaded onto the stack and gathered by [OpClosure].

    - {b Less-than}: there is no [OpLessThan]; [a < b] compiles to [b > a] by
      emitting the operands in reverse and using [OpGreaterThan], which keeps the
      VM's comparison set minimal. *)

(* The builtins, in a fixed order, so OpGetBuiltin indices are stable between
   compiler and VM. *)
let builtin_names = [ "len"; "first"; "last"; "rest"; "push"; "puts" ]

type emitted = { opcode : Code.opcode; position : int }

type scope = {
  mutable instructions : Buffer.t;  (** raw instruction bytes for this scope *)
  mutable last : emitted option;
  mutable previous : emitted option;
}

type t = {
  mutable constants : Bytecode.vm_value list;  (** reversed; index = position *)
  mutable num_constants : int;
  mutable symbol_table : Symbol_table.t;
  mutable scopes : scope list;  (** stack; head is current *)
}

exception Compile_error of string

let compile_error fmt =
  Printf.ksprintf (fun s -> raise (Compile_error s)) fmt

let new_scope () =
  { instructions = Buffer.create 64; last = None; previous = None }

let create () : t =
  let st = Symbol_table.create () in
  List.iteri (fun i name -> ignore (Symbol_table.define_builtin st i name)) builtin_names;
  { constants = []; num_constants = 0; symbol_table = st; scopes = [ new_scope () ] }

let current_scope (c : t) : scope = List.hd c.scopes

let add_constant (c : t) (v : Bytecode.vm_value) : int =
  let idx = c.num_constants in
  c.constants <- v :: c.constants;
  c.num_constants <- c.num_constants + 1;
  idx

(** Append an instruction to the current scope and return its start position. *)
let emit (c : t) (op : Code.opcode) (operands : int list) : int =
  let scope = current_scope c in
  let pos = Buffer.length scope.instructions in
  Buffer.add_bytes scope.instructions (Code.make op operands);
  scope.previous <- scope.last;
  scope.last <- Some { opcode = op; position = pos };
  pos

let last_is (c : t) (op : Code.opcode) : bool =
  match (current_scope c).last with
  | Some e -> e.opcode = op
  | None -> false

(** Remove the last instruction (used to drop a trailing OpPop so an [if]
    expression's value is left on the stack). *)
let remove_last_pop (c : t) : unit =
  let scope = current_scope c in
  match scope.last with
  | Some e ->
      let truncated = Buffer.sub scope.instructions 0 e.position in
      scope.instructions <- Buffer.create 64;
      Buffer.add_string scope.instructions truncated;
      scope.last <- scope.previous
  | None -> ()

(** Overwrite the operand of a previously-emitted jump (back-patching). *)
let change_operand (c : t) (op_pos : int) (operand : int) : unit =
  let scope = current_scope c in
  let bytes = Buffer.to_bytes scope.instructions in
  let op = Code.opcode_of_byte (Bytes.get_uint8 bytes op_pos) in
  let replacement = Code.make op [ operand ] in
  Bytes.blit replacement 0 bytes op_pos (Bytes.length replacement);
  scope.instructions <- Buffer.create (Bytes.length bytes);
  Buffer.add_bytes scope.instructions bytes

let enter_scope (c : t) : unit =
  c.scopes <- new_scope () :: c.scopes;
  c.symbol_table <- Symbol_table.enclosed c.symbol_table

let leave_scope (c : t) : bytes =
  let scope = current_scope c in
  let ins = Buffer.to_bytes scope.instructions in
  c.scopes <- List.tl c.scopes;
  (match c.symbol_table.Symbol_table.outer with
   | Some outer -> c.symbol_table <- outer
   | None -> compile_error "leave_scope at global scope");
  ins

(** Load the value addressed by a resolved symbol onto the stack. *)
let load_symbol (c : t) (sym : Symbol_table.symbol) : unit =
  match sym.scope with
  | Symbol_table.Global -> ignore (emit c Code.OpGetGlobal [ sym.index ])
  | Symbol_table.Local -> ignore (emit c Code.OpGetLocal [ sym.index ])
  | Symbol_table.Builtin -> ignore (emit c Code.OpGetBuiltin [ sym.index ])
  | Symbol_table.Free -> ignore (emit c Code.OpGetFree [ sym.index ])

let rec compile_program (c : t) (program : Ast.program) : unit =
  List.iter (compile_statement c) program

and compile_statement (c : t) (stmt : Ast.statement) : unit =
  match stmt with
  | Ast.Expression_stmt { expr; _ } ->
      compile_expression c expr;
      ignore (emit c Code.OpPop [])
  | Ast.Let { name; value; _ } ->
      (* Define BEFORE compiling the value so recursive references resolve. *)
      let sym = Symbol_table.define c.symbol_table name in
      compile_expression c value;
      let op =
        match sym.scope with
        | Symbol_table.Global -> Code.OpSetGlobal
        | _ -> Code.OpSetLocal
      in
      ignore (emit c op [ sym.index ])
  | Ast.Return { value; _ } ->
      compile_expression c value;
      ignore (emit c Code.OpReturnValue [])

and compile_block (c : t) (block : Ast.block) : unit =
  List.iter (compile_statement c) block

and compile_expression (c : t) (expr : Ast.expression) : unit =
  match expr with
  | Ast.Integer { value; _ } ->
      let idx = add_constant c (Bytecode.Integer value) in
      ignore (emit c Code.OpConstant [ idx ])
  | Ast.String_lit { value; _ } ->
      let idx = add_constant c (Bytecode.String value) in
      ignore (emit c Code.OpConstant [ idx ])
  | Ast.Boolean { value; _ } ->
      ignore (emit c (if value then Code.OpTrue else Code.OpFalse) [])
  | Ast.Prefix { op; right; _ } -> (
      compile_expression c right;
      match op with
      | "-" -> ignore (emit c Code.OpMinus [])
      | "!" -> ignore (emit c Code.OpBang [])
      | _ -> compile_error "unknown prefix operator %s" op)
  | Ast.Infix { left; op; right; _ } -> compile_infix c op left right
  | Ast.Identifier { name; pos } -> (
      match Symbol_table.resolve c.symbol_table name with
      | Some sym -> load_symbol c sym
      | None ->
          compile_error "[%d:%d] undefined variable: %s" pos.line pos.column
            name)
  | Ast.If { condition; consequence; alternative; _ } ->
      compile_if c condition consequence alternative
  | Ast.Array_lit { elements; _ } ->
      List.iter (compile_expression c) elements;
      ignore (emit c Code.OpArray [ List.length elements ])
  | Ast.Hash_lit { pairs; _ } ->
      (* Sort by rendered key for deterministic output. *)
      let pairs =
        List.sort
          (fun (k1, _) (k2, _) ->
            compare (Ast.string_of_expression k1) (Ast.string_of_expression k2))
          pairs
      in
      List.iter
        (fun (k, v) ->
          compile_expression c k;
          compile_expression c v)
        pairs;
      ignore (emit c Code.OpHash [ List.length pairs * 2 ])
  | Ast.Index { left; index; _ } ->
      compile_expression c left;
      compile_expression c index;
      ignore (emit c Code.OpIndex [])
  | Ast.Function_lit { params; body; _ } ->
      compile_function c params body
  | Ast.Call { fn; args; _ } ->
      compile_expression c fn;
      List.iter (compile_expression c) args;
      ignore (emit c Code.OpCall [ List.length args ])

and compile_infix (c : t) (op : string) (left : Ast.expression)
    (right : Ast.expression) : unit =
  if op = "<" then (
    (* Compile a < b as b > a: emit operands reversed, use OpGreaterThan. *)
    compile_expression c right;
    compile_expression c left;
    ignore (emit c Code.OpGreaterThan []))
  else (
    compile_expression c left;
    compile_expression c right;
    match op with
    | "+" -> ignore (emit c Code.OpAdd [])
    | "-" -> ignore (emit c Code.OpSub [])
    | "*" -> ignore (emit c Code.OpMul [])
    | "/" -> ignore (emit c Code.OpDiv [])
    | ">" -> ignore (emit c Code.OpGreaterThan [])
    | "==" -> ignore (emit c Code.OpEqual [])
    | "!=" -> ignore (emit c Code.OpNotEqual [])
    | _ -> compile_error "unknown infix operator %s" op)

and compile_if (c : t) (condition : Ast.expression) (consequence : Ast.block)
    (alternative : Ast.block option) : unit =
  compile_expression c condition;
  (* Placeholder jump target 9999, patched once we know where to jump. *)
  let jump_not_truthy = emit c Code.OpJumpNotTruthy [ 9999 ] in
  compile_block c consequence;
  if last_is c Code.OpPop then remove_last_pop c;
  let jump = emit c Code.OpJump [ 9999 ] in
  let after_consequence = Buffer.length (current_scope c).instructions in
  change_operand c jump_not_truthy after_consequence;
  (match alternative with
   | None -> ignore (emit c Code.OpNull [])
   | Some alt ->
       compile_block c alt;
       if last_is c Code.OpPop then remove_last_pop c);
  let after_alternative = Buffer.length (current_scope c).instructions in
  change_operand c jump after_alternative

and compile_function (c : t) (params : string list) (body : Ast.block) : unit =
  enter_scope c;
  List.iter (fun p -> ignore (Symbol_table.define c.symbol_table p)) params;
  compile_block c body;
  (* If the body ended with an expression statement, its OpPop must become an
     OpReturnValue so the function yields that value. *)
  if last_is c Code.OpPop then (
    remove_last_pop c;
    ignore (emit c Code.OpReturnValue []))
  else if not (last_is c Code.OpReturnValue) then
    ignore (emit c Code.OpReturn []);
  let free_symbols = c.symbol_table.Symbol_table.free_symbols in
  let num_locals = c.symbol_table.Symbol_table.num_definitions in
  let instructions = leave_scope c in
  (* Load the free variables (from the ENCLOSING scope, which is now current)
     so OpClosure can capture them. *)
  List.iter (fun sym -> load_symbol c sym) free_symbols;
  let compiled =
    Bytecode.Compiled_function
      { instructions; num_locals; num_parameters = List.length params }
  in
  let idx = add_constant c compiled in
  ignore (emit c Code.OpClosure [ idx; List.length free_symbols ])

(* ------------------------------------------------------------------ *)
(* The bytecode product handed to the VM                                *)
(* ------------------------------------------------------------------ *)

type bytecode = {
  instructions : bytes;
  constants : Bytecode.vm_value array;
}

let compile (program : Ast.program) : (bytecode, string) result =
  let c = create () in
  try
    compile_program c program;
    let ins = Buffer.to_bytes (current_scope c).instructions in
    Ok { instructions = ins; constants = Array.of_list (List.rev c.constants) }
  with Compile_error msg -> Error msg

let%expect_test "compile integer arithmetic" =
  (match Parser.parse "1 + 2" with
   | Ok prog -> (
       match compile prog with
       | Ok bc -> print_string (Code.disassemble bc.instructions)
       | Error e -> print_endline e)
   | Error errs -> List.iter print_endline errs);
  [%expect
    {|
    0000 OpConstant 0
    0003 OpConstant 1
    0006 OpAdd
    0007 OpPop |}]

let%expect_test "compile a conditional" =
  (match Parser.parse "if (true) { 10 }; 3333;" with
   | Ok prog -> (
       match compile prog with
       | Ok bc -> print_string (Code.disassemble bc.instructions)
       | Error e -> print_endline e)
   | Error errs -> List.iter print_endline errs);
  [%expect
    {|
    0000 OpTrue
    0001 OpJumpNotTruthy 10
    0004 OpConstant 0
    0007 OpJump 11
    0010 OpNull
    0011 OpPop
    0012 OpConstant 1
    0015 OpPop |}]
