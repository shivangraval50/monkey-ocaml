(** Hindley–Milner type inference (Algorithm W).

    This is the optional stage that runs over the AST {e before} evaluation and
    proves the program is well-typed without the programmer writing a single
    type annotation. It is the most type-systems-resonant component of the whole
    project, because it is exactly the family of problems that languages like
    OCaml are built on.

    The pieces:

    - {b Types} ([ty]): integers, booleans, strings, functions, arrays, and
      type {e variables}. A type variable is a mutable cell that is either
      [Unbound] (not yet known) or [Link]ed to another type once unification has
      solved it. This mutable, union-find–style representation makes
      unification near-linear and is the standard efficient encoding.

    - {b Schemes} ([scheme]): a type together with the set of variables that are
      universally quantified ("forall"). [let]-bound names get generalized to
      schemes so that, e.g., the identity function can be used at many types.

    - {b Unification}: the workhorse. To make two types equal, structurally
      match them, binding type variables as needed, and fail with a clear error
      if they cannot be reconciled. An "occurs check" prevents constructing an
      infinite type.

    - {b Generalization and instantiation}: at a [let], free type variables not
      bound in the surrounding environment are generalized (quantified); at each
      {e use} of a polymorphic name, the scheme is instantiated with fresh
      variables so different uses do not interfere.

    The "level"/rank mechanism (a single integer per binder depth) is the
    well-known optimisation that makes generalization sound and fast without
    scanning the whole environment for free variables. *)

type level = int

type ty =
  | TInt
  | TBool
  | TString
  | TArrow of ty * ty  (** function type: argument -> result *)
  | TArray of ty
  | TVar of tvar ref

and tvar =
  | Unbound of int * level  (** unique id, and the level at which it was born *)
  | Link of ty

(** A type scheme: [forall qvars. ty]. The quantified variables are stored as
    their unique ids. *)
type scheme = { qvars : int list; ty : ty }

exception Type_error of string

let type_error fmt = Printf.ksprintf (fun s -> raise (Type_error s)) fmt

(* ------------------------------------------------------------------ *)
(* Fresh variable supply and current level                              *)
(* ------------------------------------------------------------------ *)

let current_level = ref 1
let enter_level () = incr current_level
let leave_level () = decr current_level

let gensym_counter = ref 0

let new_var () : ty =
  incr gensym_counter;
  TVar (ref (Unbound (!gensym_counter, !current_level)))

(* ------------------------------------------------------------------ *)
(* Following links                                                      *)
(* ------------------------------------------------------------------ *)

(** Follow [Link] chains to the representative type. Does not mutate (no path
    compression here, kept simple for readability). *)
let rec repr (t : ty) : ty =
  match t with
  | TVar ({ contents = Link t' } as r) ->
      let rt = repr t' in
      r := Link rt;
      (* path compression *)
      rt
  | _ -> t

(* ------------------------------------------------------------------ *)
(* Occurs check + level adjustment                                      *)
(* ------------------------------------------------------------------ *)

(** While checking whether [id] occurs in [t] (which would create an infinite
    type), also lower the level of any unbound variable encountered to at most
    [lvl]. Lowering levels is what keeps generalization correct: a variable that
    appears under an outer binder must not be generalized at an inner one. *)
let rec occurs_and_adjust (id : int) (lvl : level) (t : ty) : unit =
  match repr t with
  | TVar ({ contents = Unbound (id', lvl') } as r) ->
      if id' = id then type_error "occurs check failed: infinite type";
      let min_lvl = if lvl' < lvl then lvl' else lvl in
      r := Unbound (id', min_lvl)
  | TVar { contents = Link _ } -> assert false (* repr removed links *)
  | TArrow (a, b) ->
      occurs_and_adjust id lvl a;
      occurs_and_adjust id lvl b
  | TArray a -> occurs_and_adjust id lvl a
  | TInt | TBool | TString -> ()

(* ------------------------------------------------------------------ *)
(* Unification                                                          *)
(* ------------------------------------------------------------------ *)

let rec unify (t1 : ty) (t2 : ty) : unit =
  let t1 = repr t1 and t2 = repr t2 in
  if t1 == t2 then ()
  else
    match (t1, t2) with
    | TInt, TInt | TBool, TBool | TString, TString -> ()
    | TArrow (a1, b1), TArrow (a2, b2) ->
        unify a1 a2;
        unify b1 b2
    | TArray a, TArray b -> unify a b
    | TVar ({ contents = Unbound (id, lvl) } as r), t
    | t, TVar ({ contents = Unbound (id, lvl) } as r) ->
        occurs_and_adjust id lvl t;
        r := Link t
    | _ ->
        type_error "cannot unify %s with %s" (string_of_ty t1)
          (string_of_ty t2)

(* ------------------------------------------------------------------ *)
(* Pretty-printing types (with readable variable names a, b, c, ...)    *)
(* ------------------------------------------------------------------ *)

and string_of_ty (t : ty) : string =
  let names : (int, string) Hashtbl.t = Hashtbl.create 16 in
  let counter = ref 0 in
  let name_of id =
    match Hashtbl.find_opt names id with
    | Some n -> n
    | None ->
        let n =
          let letter = Char.chr (Char.code 'a' + (!counter mod 26)) in
          let suffix = !counter / 26 in
          if suffix = 0 then Printf.sprintf "'%c" letter
          else Printf.sprintf "'%c%d" letter suffix
        in
        incr counter;
        Hashtbl.add names id n;
        n
  in
  let rec go t =
    match repr t with
    | TInt -> "int"
    | TBool -> "bool"
    | TString -> "string"
    | TArray a -> Printf.sprintf "[%s]" (go a)
    | TVar { contents = Unbound (id, _) } -> name_of id
    | TVar { contents = Link _ } -> assert false
    | TArrow (a, b) ->
        let sa =
          match repr a with
          | TArrow _ -> Printf.sprintf "(%s)" (go a)
          | _ -> go a
        in
        Printf.sprintf "%s -> %s" sa (go b)
  in
  go t

(* ------------------------------------------------------------------ *)
(* Generalization and instantiation                                    *)
(* ------------------------------------------------------------------ *)

(** Generalize [t] into a scheme: any unbound variable whose level is deeper
    than the current level is not used in the outer scope and may be quantified.
    The level trick avoids walking the environment. *)
let generalize (t : ty) : scheme =
  let qvars = ref [] in
  let rec go t =
    match repr t with
    | TVar { contents = Unbound (id, lvl) } ->
        if lvl > !current_level && not (List.mem id !qvars) then
          qvars := id :: !qvars
    | TArrow (a, b) ->
        go a;
        go b
    | TArray a -> go a
    | TInt | TBool | TString -> ()
    | TVar { contents = Link _ } -> assert false
  in
  go t;
  { qvars = !qvars; ty = t }

(** Instantiate a scheme by replacing each quantified variable with a fresh one,
    so distinct uses of a polymorphic value get independent types. *)
let instantiate (s : scheme) : ty =
  let subst : (int, ty) Hashtbl.t = Hashtbl.create 8 in
  List.iter (fun id -> Hashtbl.add subst id (new_var ())) s.qvars;
  let rec go t =
    match repr t with
    | TVar { contents = Unbound (id, _) } as tv -> (
        match Hashtbl.find_opt subst id with Some t' -> t' | None -> tv)
    | TArrow (a, b) -> TArrow (go a, go b)
    | TArray a -> TArray (go a)
    | (TInt | TBool | TString) as t -> t
    | TVar { contents = Link _ } -> assert false
  in
  go s.ty

(* ------------------------------------------------------------------ *)
(* The typing environment                                              *)
(* ------------------------------------------------------------------ *)

module Env = Map.Make (String)

type tenv = scheme Env.t

(** Built-in functions get hand-written schemes. Some are genuinely polymorphic
    (e.g. [first : forall a. [a] -> a]). *)
let builtin_scheme (name : string) : scheme option =
  incr gensym_counter;
  let fresh () = new_var () in
  match name with
  | "len" ->
      let a = fresh () in
      Some (generalize (TArrow (TArray a, TInt)))
  | "first" | "last" ->
      let a = fresh () in
      Some (generalize (TArrow (TArray a, a)))
  | "rest" ->
      let a = fresh () in
      Some (generalize (TArrow (TArray a, TArray a)))
  | "push" ->
      let a = fresh () in
      Some (generalize (TArrow (TArray a, TArrow (a, TArray a))))
  | "puts" ->
      let a = fresh () in
      Some (generalize (TArrow (a, TInt)))
  | _ -> None

(* ------------------------------------------------------------------ *)
(* Inference (Algorithm W, in the syntax-directed style)                *)
(* ------------------------------------------------------------------ *)

let rec infer (env : tenv) (e : Ast.expression) : ty =
  match e with
  | Ast.Integer _ -> TInt
  | Ast.Boolean _ -> TBool
  | Ast.String_lit _ -> TString
  | Ast.Identifier { name; pos } -> (
      match Env.find_opt name env with
      | Some s -> instantiate s
      | None -> (
          match builtin_scheme name with
          | Some s -> instantiate s
          | None ->
              type_error "[%d:%d] unbound identifier: %s" pos.line pos.column
                name))
  | Ast.Prefix { op; right; _ } -> (
      let tr = infer env right in
      match op with
      | "-" ->
          unify tr TInt;
          TInt
      | "!" ->
          unify tr TBool;
          TBool
      | _ -> type_error "unknown prefix operator %s" op)
  | Ast.Infix { left; op; right; _ } -> infer_infix env op left right
  | Ast.If { condition; consequence; alternative; _ } ->
      let tc = infer env condition in
      unify tc TBool;
      let t_then = infer_block env consequence in
      let t_else =
        match alternative with
        | Some alt -> infer_block env alt
        | None ->
            (* An if with no else can yield "null"; we model that by unifying
               with a fresh variable, i.e. it imposes no constraint. A stricter
               language would require both branches. *)
            new_var ()
      in
      unify t_then t_else;
      t_then
  | Ast.Function_lit { params; body; _ } ->
      (* Each parameter gets a fresh monomorphic type variable, bound in the
         body's environment. The function's type is param_types -> body_type,
         curried for multiple parameters. *)
      let param_tys = List.map (fun _ -> new_var ()) params in
      let body_env =
        List.fold_left2
          (fun acc name ty -> Env.add name { qvars = []; ty } acc)
          env params param_tys
      in
      let t_body = infer_block body_env body in
      List.fold_right (fun pt acc -> TArrow (pt, acc)) param_tys t_body
  | Ast.Call { fn; args; _ } ->
      let t_fn = infer env fn in
      let t_args = List.map (infer env) args in
      let t_ret = new_var () in
      (* Build expected arrow type arg1 -> arg2 -> ... -> ret and unify. *)
      let expected =
        List.fold_right (fun a acc -> TArrow (a, acc)) t_args t_ret
      in
      unify t_fn expected;
      t_ret
  | Ast.Array_lit { elements; _ } -> (
      match elements with
      | [] -> TArray (new_var ())
      | first :: rest ->
          let t = infer env first in
          List.iter (fun e -> unify (infer env e) t) rest;
          TArray t)
  | Ast.Index { left; index; _ } ->
      let t_left = infer env left in
      let t_index = infer env index in
      unify t_index TInt;
      let elem = new_var () in
      unify t_left (TArray elem);
      elem
  | Ast.Hash_lit _ ->
      (* Hashes are heterogeneous in Monkey; we do not give them a precise HM
         type here. Treat as a fresh variable so they do not break inference of
         surrounding code. A fuller treatment would add row types. *)
      new_var ()

and infer_infix (env : tenv) (op : string) (left : Ast.expression)
    (right : Ast.expression) : ty =
  let tl = infer env left and tr = infer env right in
  match op with
  | "+" ->
      (* Overloaded for int and string addition; resolve by unifying the two
         sides and requiring the result be int or string. We model the common
         case (int) and special-case string by trying string first. *)
      (match (repr tl, repr tr) with
       | TString, _ | _, TString ->
           unify tl TString;
           unify tr TString;
           TString
       | _ ->
           unify tl TInt;
           unify tr TInt;
           TInt)
  | "-" | "*" | "/" ->
      unify tl TInt;
      unify tr TInt;
      TInt
  | "<" | ">" ->
      unify tl TInt;
      unify tr TInt;
      TBool
  | "==" | "!=" ->
      unify tl tr;
      TBool
  | _ -> type_error "unknown infix operator %s" op

(** Inferring a block: [let] bindings extend the environment with {e generalized}
    schemes (this is where polymorphism is introduced), and the block's type is
    the type of its final expression. *)
and infer_block (env : tenv) (block : Ast.block) : ty =
  let rec loop env last = function
    | [] -> last
    | stmt :: rest -> (
        match stmt with
        | Ast.Let { name; value; _ } ->
            enter_level ();
            let t_value = infer env value in
            leave_level ();
            let scheme = generalize t_value in
            loop (Env.add name scheme env) last rest
        | Ast.Return { value; _ } ->
            let t = infer env value in
            loop env t rest
        | Ast.Expression_stmt { expr; _ } ->
            let t = infer env expr in
            loop env t rest)
  in
  loop env TInt block (* default type for an empty block is int by convention *)

(** Top-level inference over a whole program. Returns the inferred type of the
    final statement, or an error string. Each top-level [let] generalizes, so
    later statements can use earlier bindings polymorphically. *)
let infer_program (program : Ast.program) : (ty, string) result =
  current_level := 1;
  gensym_counter := 0;
  let rec loop env last = function
    | [] -> last
    | stmt :: rest -> (
        match stmt with
        | Ast.Let { name; value; _ } ->
            enter_level ();
            let t_value = infer env value in
            leave_level ();
            let scheme = generalize t_value in
            loop (Env.add name scheme env) last rest
        | Ast.Return { value; _ } -> loop env (infer env value) rest
        | Ast.Expression_stmt { expr; _ } -> loop env (infer env expr) rest)
  in
  try Ok (loop Env.empty TInt program) with Type_error msg -> Error msg

(** Convenience: infer the type of a source string and render it. *)
let infer_string (src : string) : string =
  match Parser.parse src with
  | Error errs -> "parse error: " ^ String.concat "; " errs
  | Ok prog -> (
      match infer_program prog with
      | Ok t -> string_of_ty t
      | Error msg -> "type error: " ^ msg)

let%expect_test "monomorphic inference" =
  List.iter
    (fun src -> Printf.printf "%-30s : %s\n" src (infer_string src))
    [ "5"; "true"; {|"hi"|}; "1 + 2"; "1 < 2"; "[1, 2, 3]"; "!true" ];
  [%expect
    {|
    5                              : int
    true                           : bool
    "hi"                           : string
    1 + 2                          : int
    1 < 2                          : bool
    [1, 2, 3]                      : [int]
    !true                          : bool |}]

let%expect_test "function types are inferred" =
  List.iter
    (fun src -> Printf.printf "%s\n  : %s\n" src (infer_string src))
    [
      "fn(x) { x + 1 }";
      "fn(x, y) { x + y }";
      "fn(x) { x }";
      "fn(f, x) { f(x) }";
    ];
  [%expect
    {|
    fn(x) { x + 1 }
      : int -> int
    fn(x, y) { x + y }
      : int -> int -> int
    fn(x) { x }
      : 'a -> 'a
    fn(f, x) { f(x) }
      : ('a -> 'b) -> 'a -> 'b |}]

let%expect_test "let-polymorphism: identity used at two types" =
  let src =
    {|
    let id = fn(x) { x };
    let a = id(5);
    let b = id(true);
    id
  |}
  in
  Printf.printf "%s" (infer_string src);
  [%expect {| 'a -> 'a |}]

let%expect_test "type errors are caught before evaluation" =
  List.iter
    (fun src -> Printf.printf "%-22s => %s\n" src (infer_string src))
    [ "5 + true"; "if (1) { 2 }"; "[1, true]"; "fn(x) { x(x) }" ];
  [%expect
    {|
    5 + true               => type error: cannot unify int with bool
    if (1) { 2 }           => type error: cannot unify int with bool
    [1, true]              => type error: cannot unify int with bool
    fn(x) { x(x) }         => type error: occurs check failed: infinite type |}]
