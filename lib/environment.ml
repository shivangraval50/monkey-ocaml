(** The environment: a mutable map from names to values, with an [outer] link.

    The [outer] chain is the mechanism behind lexical scope. {!enclosed} creates
    a fresh scope whose parent is the environment supplied — for a function
    call, that parent is the {e closure's} captured environment, which is how a
    closure sees the variables from where it was defined.

    The type itself lives in {!Object} so that {!Object.t} can refer to it (a
    function value holds its environment); this module just provides operations. *)

type t = Object.env

let create () : t = { Object.store = Hashtbl.create 16; outer = None }

let enclosed (outer : t) : t =
  { Object.store = Hashtbl.create 16; outer = Some outer }

(** Look up [name], walking outward through enclosing scopes. *)
let rec get (env : t) (name : string) : Object.t option =
  match Hashtbl.find_opt env.Object.store name with
  | Some v -> Some v
  | None -> (
      match env.Object.outer with
      | Some outer -> get outer name
      | None -> None)

let set (env : t) (name : string) (value : Object.t) : unit =
  Hashtbl.replace env.Object.store name value
