(** Values that exist only in the compiled (bytecode) world.

    The tree-walking interpreter reuses {!Object.t} directly, but the VM needs a
    notion of a {e compiled function} (a blob of instructions plus frame
    metadata) and a {e closure} (a compiled function paired with its captured
    free variables). We keep these in their own module so {!Object} stays the
    shared, source-level value type and the VM layers its own value variant on
    top.

    [vm_value] is the VM's runtime value. It mirrors {!Object.t} for the common
    cases (so results compare equal across the two backends) but adds
    [Compiled_function] and [Closure]. *)

type compiled_function = {
  instructions : bytes;
  num_locals : int;
  num_parameters : int;
}

type vm_value =
  | Integer of int
  | Boolean of bool
  | String of string
  | Null
  | Array of vm_value array
  | Hash of (Object.hash_key, vm_hash_pair) Hashtbl.t
  | Compiled_function of compiled_function
  | Closure of { fn : compiled_function; free : vm_value array }
  | Builtin of { name : string; fn : vm_value list -> vm_value }
  | Error of string

and vm_hash_pair = { key : vm_value; value : vm_value }

let rec inspect (v : vm_value) : string =
  match v with
  | Integer n -> string_of_int n
  | Boolean b -> string_of_bool b
  | String s -> s
  | Null -> "null"
  | Array elems ->
      Printf.sprintf "[%s]"
        (String.concat ", " (Array.to_list (Array.map inspect elems)))
  | Hash tbl ->
      let pairs =
        Hashtbl.fold
          (fun _ { key; value } acc ->
            Printf.sprintf "%s: %s" (inspect key) (inspect value) :: acc)
          tbl []
      in
      Printf.sprintf "{%s}" (String.concat ", " pairs)
  | Compiled_function _ -> "<compiled function>"
  | Closure _ -> "<closure>"
  | Builtin { name; _ } -> Printf.sprintf "<builtin %s>" name
  | Error msg -> Printf.sprintf "ERROR: %s" msg

let type_name (v : vm_value) : string =
  match v with
  | Integer _ -> "INTEGER"
  | Boolean _ -> "BOOLEAN"
  | String _ -> "STRING"
  | Null -> "NULL"
  | Array _ -> "ARRAY"
  | Hash _ -> "HASH"
  | Compiled_function _ -> "COMPILED_FUNCTION"
  | Closure _ -> "CLOSURE"
  | Builtin _ -> "BUILTIN"
  | Error _ -> "ERROR"

let is_truthy (v : vm_value) : bool =
  match v with Null -> false | Boolean b -> b | _ -> true

let hash_key_of (v : vm_value) : (Object.hash_key, string) result =
  match v with
  | Integer n -> Ok (Object.Int_key n)
  | Boolean b -> Ok (Object.Bool_key b)
  | String s -> Ok (Object.String_key s)
  | _ -> Error (Printf.sprintf "unusable as hash key: %s" (type_name v))
