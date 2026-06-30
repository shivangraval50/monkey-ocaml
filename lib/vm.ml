(** The stack-based virtual machine.

    It executes {!Compiler.bytecode} in a tight fetch-decode-execute loop. State:

    - a {b stack} of {!Bytecode.vm_value}s (the operand stack),
    - a {b globals} array (top-level bindings, addressed by index),
    - a {b frame stack} of call frames. Each frame holds the closure being
      executed, an instruction pointer, and a {e base pointer} into the operand
      stack below which the frame's locals live. Calling a function pushes a
      frame; returning pops it and leaves the return value on the stack.

    Closures are first-class: [OpClosure] pops the captured free variables off
    the stack and stores them in the {!Bytecode.Closure}, and [OpGetFree] reads
    them back during the body's execution. This is the compiled-world analogue
    of the tree-walker's environment capture.

    The VM also drives the garbage collector: it exposes its live roots (stack,
    globals, frames) so {!Gc_monkey} can trace from them. *)

let stack_size = 2048
let globals_size = 65536
let max_frames = 1024

type frame = {
  cl : Bytecode.vm_value;  (** the Closure being executed *)
  mutable ip : int;  (** instruction pointer within the closure's fn *)
  base_pointer : int;  (** stack index where this frame's locals begin *)
}

type t = {
  constants : Bytecode.vm_value array;
  stack : Bytecode.vm_value array;
  mutable sp : int;  (** points to the next free slot; top is stack.(sp-1) *)
  globals : Bytecode.vm_value array;
  frames : frame array;
  mutable frames_index : int;
}

exception Vm_error of string

let vm_error fmt = Printf.ksprintf (fun s -> raise (Vm_error s)) fmt

let const_true = Bytecode.Boolean true
let const_false = Bytecode.Boolean false
let const_null = Bytecode.Null
let bool_obj b = if b then const_true else const_false

(* The builtin table, in the same fixed order the compiler used, adapted to
   operate on vm_value. *)
let vm_builtins : (string * (Bytecode.vm_value list -> Bytecode.vm_value)) list =
  let err fmt = Printf.ksprintf (fun s -> Bytecode.Error s) fmt in
  [
    ( "len",
      function
      | [ Bytecode.String s ] -> Bytecode.Integer (String.length s)
      | [ Bytecode.Array a ] -> Bytecode.Integer (Array.length a)
      | [ o ] -> err "argument to `len` not supported, got %s" (Bytecode.type_name o)
      | args -> err "wrong number of arguments to `len`: got %d, want 1" (List.length args) );
    ( "first",
      function
      | [ Bytecode.Array a ] -> if Array.length a = 0 then const_null else a.(0)
      | [ o ] -> err "argument to `first` must be ARRAY, got %s" (Bytecode.type_name o)
      | args -> err "wrong number of arguments to `first`: got %d, want 1" (List.length args) );
    ( "last",
      function
      | [ Bytecode.Array a ] ->
          let n = Array.length a in
          if n = 0 then const_null else a.(n - 1)
      | [ o ] -> err "argument to `last` must be ARRAY, got %s" (Bytecode.type_name o)
      | args -> err "wrong number of arguments to `last`: got %d, want 1" (List.length args) );
    ( "rest",
      function
      | [ Bytecode.Array a ] ->
          let n = Array.length a in
          if n = 0 then const_null else Bytecode.Array (Array.sub a 1 (n - 1))
      | [ o ] -> err "argument to `rest` must be ARRAY, got %s" (Bytecode.type_name o)
      | args -> err "wrong number of arguments to `rest`: got %d, want 1" (List.length args) );
    ( "push",
      function
      | [ Bytecode.Array a; v ] ->
          let n = Array.length a in
          let out = Array.make (n + 1) v in
          Array.blit a 0 out 0 n;
          out.(n) <- v;
          Bytecode.Array out
      | [ o; _ ] -> err "first argument to `push` must be ARRAY, got %s" (Bytecode.type_name o)
      | args -> err "wrong number of arguments to `push`: got %d, want 2" (List.length args) );
    ( "puts",
      fun args ->
        List.iter (fun a -> Builtins.emit (Bytecode.inspect a)) args;
        const_null );
  ]

let builtin_by_index (i : int) : Bytecode.vm_value =
  let name, fn = List.nth vm_builtins i in
  Bytecode.Builtin { name; fn }

let current_frame (vm : t) : frame = vm.frames.(vm.frames_index - 1)

let push_frame (vm : t) (f : frame) : unit =
  if vm.frames_index >= max_frames then vm_error "frame stack overflow";
  vm.frames.(vm.frames_index) <- f;
  vm.frames_index <- vm.frames_index + 1

let pop_frame (vm : t) : frame =
  vm.frames_index <- vm.frames_index - 1;
  vm.frames.(vm.frames_index)

let fn_of_closure (cl : Bytecode.vm_value) : Bytecode.compiled_function =
  match cl with
  | Bytecode.Closure { fn; _ } -> fn
  | _ -> vm_error "expected closure"

let create (bc : Compiler.bytecode) : t =
  let main_fn =
    { Bytecode.instructions = bc.Compiler.instructions; num_locals = 0; num_parameters = 0 }
  in
  let main_closure = Bytecode.Closure { fn = main_fn; free = [||] } in
  let frames = Array.make max_frames { cl = main_closure; ip = 0; base_pointer = 0 } in
  frames.(0) <- { cl = main_closure; ip = 0; base_pointer = 0 };
  {
    constants = bc.Compiler.constants;
    stack = Array.make stack_size const_null;
    sp = 0;
    globals = Array.make globals_size const_null;
    frames;
    frames_index = 1;
  }

let push (vm : t) (v : Bytecode.vm_value) : unit =
  if vm.sp >= stack_size then vm_error "stack overflow";
  vm.stack.(vm.sp) <- v;
  vm.sp <- vm.sp + 1

let pop (vm : t) : Bytecode.vm_value =
  let v = vm.stack.(vm.sp - 1) in
  vm.sp <- vm.sp - 1;
  v

let last_popped (vm : t) : Bytecode.vm_value = vm.stack.(vm.sp)

(* ------------------------------------------------------------------ *)
(* Operator helpers                                                     *)
(* ------------------------------------------------------------------ *)

let exec_binary (vm : t) (op : Code.opcode) : unit =
  let right = pop vm in
  let left = pop vm in
  match (left, right) with
  | Bytecode.Integer a, Bytecode.Integer b ->
      let r =
        match op with
        | Code.OpAdd -> a + b
        | Code.OpSub -> a - b
        | Code.OpMul -> a * b
        | Code.OpDiv -> if b = 0 then vm_error "division by zero" else a / b
        | _ -> vm_error "unknown integer operator"
      in
      push vm (Bytecode.Integer r)
  | Bytecode.String a, Bytecode.String b when op = Code.OpAdd ->
      push vm (Bytecode.String (a ^ b))
  | _ ->
      vm_error "unsupported types for binary operation: %s %s"
        (Bytecode.type_name left) (Bytecode.type_name right)

let values_equal (a : Bytecode.vm_value) (b : Bytecode.vm_value) : bool =
  match (a, b) with
  | Bytecode.Integer x, Bytecode.Integer y -> x = y
  | Bytecode.Boolean x, Bytecode.Boolean y -> x = y
  | Bytecode.String x, Bytecode.String y -> String.equal x y
  | Bytecode.Null, Bytecode.Null -> true
  | _ -> false

let exec_comparison (vm : t) (op : Code.opcode) : unit =
  let right = pop vm in
  let left = pop vm in
  match (left, right) with
  | Bytecode.Integer a, Bytecode.Integer b ->
      let r =
        match op with
        | Code.OpEqual -> a = b
        | Code.OpNotEqual -> a <> b
        | Code.OpGreaterThan -> a > b
        | _ -> vm_error "unknown integer comparison"
      in
      push vm (bool_obj r)
  | _ -> (
      match op with
      | Code.OpEqual -> push vm (bool_obj (values_equal left right))
      | Code.OpNotEqual -> push vm (bool_obj (not (values_equal left right)))
      | _ ->
          vm_error "unknown operator for %s %s" (Bytecode.type_name left)
            (Bytecode.type_name right))

let exec_index (vm : t) : unit =
  let index = pop vm in
  let left = pop vm in
  match (left, index) with
  | Bytecode.Array a, Bytecode.Integer i ->
      if i < 0 || i >= Array.length a then push vm const_null else push vm a.(i)
  | Bytecode.Hash tbl, _ -> (
      match Bytecode.hash_key_of index with
      | Error msg -> vm_error "%s" msg
      | Ok hk -> (
          match Hashtbl.find_opt tbl hk with
          | Some { value; _ } -> push vm value
          | None -> push vm const_null))
  | _ -> vm_error "index operator not supported: %s" (Bytecode.type_name left)

let build_array (vm : t) (start : int) (count : int) : Bytecode.vm_value =
  let arr = Array.make count const_null in
  for i = 0 to count - 1 do
    arr.(i) <- vm.stack.(start + i)
  done;
  Bytecode.Array arr

let build_hash (vm : t) (start : int) (count : int) : Bytecode.vm_value =
  let tbl = Hashtbl.create (count / 2) in
  let i = ref start in
  while !i < start + count do
    let key = vm.stack.(!i) in
    let value = vm.stack.(!i + 1) in
    (match Bytecode.hash_key_of key with
     | Error msg -> vm_error "%s" msg
     | Ok hk -> Hashtbl.replace tbl hk { Bytecode.key; value });
    i := !i + 2
  done;
  Bytecode.Hash tbl

(* ------------------------------------------------------------------ *)
(* Calls                                                                *)
(* ------------------------------------------------------------------ *)

let call_closure (vm : t) (cl : Bytecode.vm_value) (num_args : int) : unit =
  let fn = fn_of_closure cl in
  if num_args <> fn.Bytecode.num_parameters then
    vm_error "wrong number of arguments: want %d, got %d"
      fn.Bytecode.num_parameters num_args;
  let frame = { cl; ip = 0; base_pointer = vm.sp - num_args } in
  push_frame vm frame;
  (* Reserve stack space for locals beyond the parameters. *)
  vm.sp <- frame.base_pointer + fn.Bytecode.num_locals

let call_builtin (vm : t) (b : Bytecode.vm_value) (num_args : int) : unit =
  match b with
  | Bytecode.Builtin { fn; _ } ->
      let args =
        Array.to_list (Array.sub vm.stack (vm.sp - num_args) num_args)
      in
      let result = fn args in
      vm.sp <- vm.sp - num_args - 1;
      push vm (match result with Bytecode.Null -> const_null | r -> r)
  | _ -> vm_error "calling non-builtin"

let exec_call (vm : t) (num_args : int) : unit =
  let callee = vm.stack.(vm.sp - 1 - num_args) in
  match callee with
  | Bytecode.Closure _ -> call_closure vm callee num_args
  | Bytecode.Builtin _ -> call_builtin vm callee num_args
  | _ -> vm_error "calling non-function: %s" (Bytecode.type_name callee)

let push_closure (vm : t) (const_index : int) (num_free : int) : unit =
  match vm.constants.(const_index) with
  | Bytecode.Compiled_function fn ->
      let free = Array.make num_free const_null in
      for i = 0 to num_free - 1 do
        free.(i) <- vm.stack.(vm.sp - num_free + i)
      done;
      vm.sp <- vm.sp - num_free;
      push vm (Bytecode.Closure { fn; free })
  | _ -> vm_error "not a function: constant %d" const_index

(* ------------------------------------------------------------------ *)
(* The main loop                                                        *)
(* ------------------------------------------------------------------ *)

(** Hook the GC can install: called periodically so it can decide whether to
    collect. Default is a no-op; {!Gc_monkey} wires in a real collector. *)
let gc_hook : (t -> unit) ref = ref (fun _ -> ())

let run (vm : t) : Bytecode.vm_value =
  let continue = ref true in
  while !continue do
    let frame = current_frame vm in
    let fn = fn_of_closure frame.cl in
    let ins = fn.Bytecode.instructions in
    if frame.ip >= Bytes.length ins then continue := false
    else begin
      let op = Code.opcode_of_byte (Bytes.get_uint8 ins frame.ip) in
      let read_u16 off = Bytes.get_uint16_be ins off in
      let read_u8 off = Bytes.get_uint8 ins off in
      (match op with
       | Code.OpConstant ->
           let idx = read_u16 (frame.ip + 1) in
           frame.ip <- frame.ip + 3;
           push vm vm.constants.(idx)
       | Code.OpPop ->
           frame.ip <- frame.ip + 1;
           ignore (pop vm)
       | Code.OpAdd | Code.OpSub | Code.OpMul | Code.OpDiv ->
           frame.ip <- frame.ip + 1;
           exec_binary vm op
       | Code.OpTrue ->
           frame.ip <- frame.ip + 1;
           push vm const_true
       | Code.OpFalse ->
           frame.ip <- frame.ip + 1;
           push vm const_false
       | Code.OpNull ->
           frame.ip <- frame.ip + 1;
           push vm const_null
       | Code.OpEqual | Code.OpNotEqual | Code.OpGreaterThan ->
           frame.ip <- frame.ip + 1;
           exec_comparison vm op
       | Code.OpMinus ->
           frame.ip <- frame.ip + 1;
           (match pop vm with
            | Bytecode.Integer n -> push vm (Bytecode.Integer (-n))
            | o -> vm_error "unsupported type for negation: %s" (Bytecode.type_name o))
       | Code.OpBang ->
           frame.ip <- frame.ip + 1;
           push vm (bool_obj (not (Bytecode.is_truthy (pop vm))))
       | Code.OpJump ->
           let target = read_u16 (frame.ip + 1) in
           frame.ip <- target
       | Code.OpJumpNotTruthy ->
           let target = read_u16 (frame.ip + 1) in
           frame.ip <- frame.ip + 3;
           let cond = pop vm in
           if not (Bytecode.is_truthy cond) then frame.ip <- target
       | Code.OpSetGlobal ->
           let idx = read_u16 (frame.ip + 1) in
           frame.ip <- frame.ip + 3;
           vm.globals.(idx) <- pop vm
       | Code.OpGetGlobal ->
           let idx = read_u16 (frame.ip + 1) in
           frame.ip <- frame.ip + 3;
           push vm vm.globals.(idx)
       | Code.OpSetLocal ->
           let local = read_u8 (frame.ip + 1) in
           frame.ip <- frame.ip + 2;
           vm.stack.(frame.base_pointer + local) <- pop vm
       | Code.OpGetLocal ->
           let local = read_u8 (frame.ip + 1) in
           frame.ip <- frame.ip + 2;
           push vm vm.stack.(frame.base_pointer + local)
       | Code.OpGetBuiltin ->
           let idx = read_u8 (frame.ip + 1) in
           frame.ip <- frame.ip + 2;
           push vm (builtin_by_index idx)
       | Code.OpGetFree ->
           let idx = read_u8 (frame.ip + 1) in
           frame.ip <- frame.ip + 2;
           (match frame.cl with
            | Bytecode.Closure { free; _ } -> push vm free.(idx)
            | _ -> vm_error "OpGetFree outside a closure")
       | Code.OpArray ->
           let count = read_u8 (frame.ip + 1) in
           frame.ip <- frame.ip + 2;
           let arr = build_array vm (vm.sp - count) count in
           vm.sp <- vm.sp - count;
           push vm arr
       | Code.OpHash ->
           let count = read_u8 (frame.ip + 1) in
           frame.ip <- frame.ip + 2;
           let h = build_hash vm (vm.sp - count) count in
           vm.sp <- vm.sp - count;
           push vm h
       | Code.OpIndex ->
           frame.ip <- frame.ip + 1;
           exec_index vm
       | Code.OpCall ->
           let num_args = read_u8 (frame.ip + 1) in
           frame.ip <- frame.ip + 2;
           exec_call vm num_args
       | Code.OpReturnValue ->
           let return_value = pop vm in
           let f = pop_frame vm in
           vm.sp <- f.base_pointer - 1;
           push vm return_value
       | Code.OpReturn ->
           let f = pop_frame vm in
           vm.sp <- f.base_pointer - 1;
           push vm const_null
       | Code.OpClosure ->
           let const_index = read_u16 (frame.ip + 1) in
           let num_free = read_u8 (frame.ip + 3) in
           frame.ip <- frame.ip + 4;
           push_closure vm const_index num_free);
      !gc_hook vm
    end
  done;
  last_popped vm

(** Compile and run a source string with a fresh VM. Returns the rendered
    result or an error string. *)
let interpret (src : string) : string =
  match Parser.parse src with
  | Error errs -> "parse error: " ^ String.concat "; " errs
  | Ok prog -> (
      match Compiler.compile prog with
      | Error e -> "compile error: " ^ e
      | Ok bc -> (
          let vm = create bc in
          try Bytecode.inspect (run vm)
          with Vm_error msg -> "runtime error: " ^ msg))

let%expect_test "vm arithmetic and comparisons" =
  List.iter
    (fun src -> Printf.printf "%-20s => %s\n" src (interpret src))
    [ "1 + 2"; "(2 + 3) * 4"; "50 / 2 * 2 + 10 - 5"; "2 > 1"; "1 < 2"; "1 == 1"; "true != false" ];
  [%expect
    {|
    1 + 2                => 3
    (2 + 3) * 4          => 20
    50 / 2 * 2 + 10 - 5  => 55
    2 > 1                => true
    1 < 2                => true
    1 == 1               => true
    true != false        => true |}]

let%expect_test "vm globals, conditionals" =
  List.iter
    (fun src -> Printf.printf "%-40s => %s\n" src (interpret src))
    [
      "let one = 1; let two = 2; one + two";
      "if (true) { 10 } else { 20 }";
      "if (false) { 10 } else { 20 }";
      "if (1 > 2) { 10 }";
    ];
  [%expect
    {|
    let one = 1; let two = 2; one + two      => 3
    if (true) { 10 } else { 20 }             => 10
    if (false) { 10 } else { 20 }            => 20
    if (1 > 2) { 10 }                        => null |}]

let%expect_test "vm functions, locals, closures, recursion" =
  List.iter
    (fun src -> Printf.printf "%s\n  => %s\n" src (interpret src))
    [
      "let identity = fn(x) { x }; identity(5)";
      "let add = fn(a, b) { a + b }; add(3, add(4, 5))";
      "let newAdder = fn(x) { fn(y) { x + y } }; let addTwo = newAdder(2); addTwo(8)";
      "let fib = fn(n) { if (n < 2) { n } else { fib(n-1) + fib(n-2) } }; fib(15)";
    ];
  [%expect
    {|
    let identity = fn(x) { x }; identity(5)
      => 5
    let add = fn(a, b) { a + b }; add(3, add(4, 5))
      => 12
    let newAdder = fn(x) { fn(y) { x + y } }; let addTwo = newAdder(2); addTwo(8)
      => 10
    let fib = fn(n) { if (n < 2) { n } else { fib(n-1) + fib(n-2) } }; fib(15)
      => 610 |}]

let%expect_test "vm arrays, hashes, builtins" =
  List.iter
    (fun src -> Printf.printf "%-40s => %s\n" src (interpret src))
    [
      "[1, 2, 3][1]";
      "len([1, 2, 3])";
      "push([1, 2], 3)";
      {|{"a": 1, "b": 2}["b"]|};
      "first([10, 20, 30])";
    ];
  [%expect
    {|
    [1, 2, 3][1]                             => 2
    len([1, 2, 3])                           => 3
    push([1, 2], 3)                          => [1, 2, 3]
    {"a": 1, "b": 2}["b"]                    => 2
    first([10, 20, 30])                      => 10 |}]
