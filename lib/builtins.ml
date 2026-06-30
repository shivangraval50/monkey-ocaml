(** The built-in functions: a small standard library implemented in OCaml and
    injected into the global scope. Keeping these here (rather than scattered in
    the evaluator) keeps the evaluator focused on the language's semantics. *)

let err fmt = Printf.ksprintf (fun s -> Object.Error s) fmt

let builtin_len (args : Object.t list) : Object.t =
  match args with
  | [ Object.String s ] -> Object.Integer (String.length s)
  | [ Object.Array a ] -> Object.Integer (Array.length a)
  | [ other ] -> err "argument to `len` not supported, got %s" (Object.type_name other)
  | _ -> err "wrong number of arguments to `len`: got %d, want 1" (List.length args)

let builtin_first (args : Object.t list) : Object.t =
  match args with
  | [ Object.Array a ] -> if Array.length a = 0 then Object.Null else a.(0)
  | [ other ] -> err "argument to `first` must be ARRAY, got %s" (Object.type_name other)
  | _ -> err "wrong number of arguments to `first`: got %d, want 1" (List.length args)

let builtin_last (args : Object.t list) : Object.t =
  match args with
  | [ Object.Array a ] ->
      let n = Array.length a in
      if n = 0 then Object.Null else a.(n - 1)
  | [ other ] -> err "argument to `last` must be ARRAY, got %s" (Object.type_name other)
  | _ -> err "wrong number of arguments to `last`: got %d, want 1" (List.length args)

let builtin_rest (args : Object.t list) : Object.t =
  match args with
  | [ Object.Array a ] ->
      let n = Array.length a in
      if n = 0 then Object.Null
      else Object.Array (Array.sub a 1 (n - 1))
  | [ other ] -> err "argument to `rest` must be ARRAY, got %s" (Object.type_name other)
  | _ -> err "wrong number of arguments to `rest`: got %d, want 1" (List.length args)

let builtin_push (args : Object.t list) : Object.t =
  match args with
  | [ Object.Array a; v ] ->
      let n = Array.length a in
      let out = Array.make (n + 1) v in
      Array.blit a 0 out 0 n;
      out.(n) <- v;
      Object.Array out
  | [ other; _ ] -> err "first argument to `push` must be ARRAY, got %s" (Object.type_name other)
  | _ -> err "wrong number of arguments to `push`: got %d, want 2" (List.length args)

(** [puts] prints each argument on its own line and returns Null. The output
    sink is configurable so the in-browser REPL can capture it instead of
    writing to stdout. *)
let output_buffer : Buffer.t option ref = ref None

let emit (s : string) : unit =
  match !output_buffer with
  | Some b -> Buffer.add_string b (s ^ "\n")
  | None -> print_endline s

let builtin_puts (args : Object.t list) : Object.t =
  List.iter (fun a -> emit (Object.inspect a)) args;
  Object.Null

let all : (string * (Object.t list -> Object.t)) list =
  [
    ("len", builtin_len);
    ("first", builtin_first);
    ("last", builtin_last);
    ("rest", builtin_rest);
    ("push", builtin_push);
    ("puts", builtin_puts);
  ]

let lookup (name : string) : Object.t option =
  match List.assoc_opt name all with
  | Some fn -> Some (Object.Builtin { name; fn })
  | None -> None
