(** The symbol table resolves names to storage locations during compilation.

    A name resolves into one of four scopes:
    - {b Global}: a top-level binding, addressed by a global slot index.
    - {b Local}: a binding inside the current function, addressed by a frame
      slot index.
    - {b Free}: a variable from an enclosing function that an inner function
      closes over. Resolving a name found in an outer (non-global) scope turns
      it into a free variable of the current function, which the compiler then
      arranges to capture when it emits the [OpClosure].
    - {b Builtin}: one of the standard library functions.

    Nested scopes form a chain via [outer], mirroring lexical nesting of
    functions. The free-variable machinery is what makes compiled closures
    work. *)

type scope = Global | Local | Free | Builtin

type symbol = {
  name : string;
  scope : scope;
  index : int;
}

type t = {
  outer : t option;
  store : (string, symbol) Hashtbl.t;
  mutable num_definitions : int;
  mutable free_symbols : symbol list;  (** in definition order *)
}

let create () : t =
  { outer = None; store = Hashtbl.create 16; num_definitions = 0; free_symbols = [] }

let enclosed (outer : t) : t =
  { outer = Some outer; store = Hashtbl.create 16; num_definitions = 0; free_symbols = [] }

(** Define a name in the current scope. Globals vs. locals are distinguished by
    whether this table has an [outer]. *)
let define (st : t) (name : string) : symbol =
  let scope = match st.outer with None -> Global | Some _ -> Local in
  let sym = { name; scope; index = st.num_definitions } in
  Hashtbl.replace st.store name sym;
  st.num_definitions <- st.num_definitions + 1;
  sym

let define_builtin (st : t) (index : int) (name : string) : symbol =
  let sym = { name; scope = Builtin; index } in
  Hashtbl.replace st.store name sym;
  sym

(** Record that [original] (a symbol from an enclosing scope) is captured by the
    current function as a free variable, and return the local Free symbol that
    addresses it. *)
let define_free (st : t) (original : symbol) : symbol =
  st.free_symbols <- st.free_symbols @ [ original ];
  let sym =
    { name = original.name; scope = Free; index = List.length st.free_symbols - 1 }
  in
  Hashtbl.replace st.store original.name sym;
  sym

let rec resolve (st : t) (name : string) : symbol option =
  match Hashtbl.find_opt st.store name with
  | Some s -> Some s
  | None -> (
      match st.outer with
      | None -> None
      | Some outer -> (
          match resolve outer name with
          | None -> None
          | Some sym -> (
              match sym.scope with
              | Global | Builtin -> Some sym
              (* A local or free var found in an outer function becomes a free
                 var of this one. *)
              | Local | Free -> Some (define_free st sym))))
