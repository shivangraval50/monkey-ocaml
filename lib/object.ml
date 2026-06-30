(** The runtime object system: the values a Monkey program computes.

    The evaluator walks the AST and produces these. Functions carry a closure —
    a captured {!Environment.t} — which is what lets a function "remember" the
    variables in scope where it was defined, even when it is called somewhere
    else entirely. Getting that capture right is the milestone where the
    interpreter stops being a toy. *)

type t =
  | Integer of int
  | Boolean of bool
  | String of string
  | Null
  | Return_value of t  (** wraps a value being propagated out of a block *)
  | Function of {
      params : string list;
      body : Ast.block;
      env : env;  (** the captured environment — the closure *)
    }
  | Builtin of { name : string; fn : t list -> t }
  | Array of t array
  | Hash of (hash_key, hash_pair) Hashtbl.t
  | Error of string  (** a runtime error, propagated like Return_value *)

and hash_key =
  | Int_key of int
  | Bool_key of bool
  | String_key of string

and hash_pair = { key : t; value : t }

(** The environment is mutable and supports an [outer] link, forming a chain
    that implements lexical scope: a lookup walks outward until it finds a
    binding. A new scope (e.g. a function call frame) links to the closure's
    captured environment, not to the caller's — that distinction is exactly what
    makes scoping lexical rather than dynamic. *)
and env = {
  store : (string, t) Hashtbl.t;
  outer : env option;
}

let type_name (o : t) : string =
  match o with
  | Integer _ -> "INTEGER"
  | Boolean _ -> "BOOLEAN"
  | String _ -> "STRING"
  | Null -> "NULL"
  | Return_value _ -> "RETURN_VALUE"
  | Function _ -> "FUNCTION"
  | Builtin _ -> "BUILTIN"
  | Array _ -> "ARRAY"
  | Hash _ -> "HASH"
  | Error _ -> "ERROR"

let rec inspect (o : t) : string =
  match o with
  | Integer n -> string_of_int n
  | Boolean b -> string_of_bool b
  | String s -> s
  | Null -> "null"
  | Return_value v -> inspect v
  | Function { params; _ } ->
      Printf.sprintf "fn(%s) { ... }" (String.concat ", " params)
  | Builtin { name; _ } -> Printf.sprintf "<builtin %s>" name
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
  | Error msg -> Printf.sprintf "ERROR: %s" msg

(** Only a few value types are hashable as keys; trying to use anything else is
    a runtime error the evaluator surfaces. *)
let hash_key_of (o : t) : (hash_key, string) result =
  match o with
  | Integer n -> Ok (Int_key n)
  | Boolean b -> Ok (Bool_key b)
  | String s -> Ok (String_key s)
  | _ -> Error (Printf.sprintf "unusable as hash key: %s" (type_name o))

let is_truthy (o : t) : bool =
  match o with Null -> false | Boolean b -> b | _ -> true
