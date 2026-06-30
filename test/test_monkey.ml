(** Integration and property-based test suite.

    The inline [%expect_test] blocks in each module cover that module's
    behaviour in isolation. This suite adds two things they cannot:

    1. {b Cross-backend agreement}: for a battery of programs, the tree-walking
       evaluator and the bytecode VM must produce the same result. This is the
       single most valuable invariant in the project — two independent
       implementations of the same semantics checking each other.

    2. {b Property-based tests} (QCheck): randomly generated arithmetic
       expressions are evaluated by Monkey and compared against an OCaml
       reference evaluation, and parser round-trips are checked. Random testing
       finds edge cases hand-written examples miss. *)

(* ------------------------------------------------------------------ *)
(* Helpers                                                              *)
(* ------------------------------------------------------------------ *)

let eval_tree (src : string) : string =
  match Monkey.Parser.parse src with
  | Ok prog ->
      Monkey.Object.inspect
        (Monkey.Evaluator.run prog (Monkey.Environment.create ()))
  | Error errs -> "parse error: " ^ String.concat "; " errs

let eval_vm (src : string) : string = Monkey.Vm.interpret src

(* ------------------------------------------------------------------ *)
(* Unit tests (alcotest)                                                *)
(* ------------------------------------------------------------------ *)

let check_eval src expected () =
  Alcotest.(check string) src expected (eval_tree src)

let evaluator_tests =
  [
    ("integer", `Quick, check_eval "5 + 5 * 2" "15");
    ("boolean", `Quick, check_eval "1 < 2 == true" "true");
    ("string", `Quick, check_eval {|"foo" + "bar"|} "foobar");
    ("if-else", `Quick, check_eval "if (1 > 2) { 1 } else { 2 }" "2");
    ("closure", `Quick,
     check_eval
       "let adder = fn(x) { fn(y) { x + y } }; adder(3)(4)" "7");
    ("recursion", `Quick,
     check_eval
       "let fact = fn(n) { if (n == 0) { 1 } else { n * fact(n - 1) } }; fact(5)"
       "120");
    ("array-map", `Quick,
     check_eval
       "let m = fn(a,f){let it=fn(a,acc){if(len(a)==0){acc}else{it(rest(a),push(acc,f(first(a))))}};it(a,[])}; m([1,2,3], fn(x){x*x})"
       "[1, 4, 9]");
  ]

let check_type src expected () =
  Alcotest.(check string) src expected (Monkey.Type_infer.infer_string src)

let type_tests =
  [
    ("int", `Quick, check_type "1 + 2" "int");
    ("identity", `Quick, check_type "fn(x){x}" "'a -> 'a");
    ("apply", `Quick, check_type "fn(f,x){f(x)}" "('a -> 'b) -> 'a -> 'b");
    ("array", `Quick, check_type "[1,2,3]" "[int]");
    ("type-error", `Quick,
     check_type "1 + true" "type error: cannot unify bool with int");
  ]

(* ------------------------------------------------------------------ *)
(* Cross-backend agreement                                              *)
(* ------------------------------------------------------------------ *)

let agreement_programs =
  [
    "1 + 2 * 3 - 4";
    "(10 + 2) * 3";
    "if (5 > 3) { 100 } else { 200 }";
    "let x = 5; let y = 10; x * y + 1";
    "let add = fn(a, b) { a + b }; add(20, 22)";
    "let fib = fn(n){if(n<2){n}else{fib(n-1)+fib(n-2)}}; fib(12)";
    "let c = fn(x){fn(y){fn(z){x+y+z}}}; c(1)(2)(3)";
    "[1,2,3][2]";
    "len([1,2,3,4])";
    "let twice = fn(f,x){f(f(x))}; twice(fn(n){n*2}, 3)";
  ]

let check_agreement src () =
  Alcotest.(check string)
    ("agreement: " ^ src) (eval_tree src) (eval_vm src)

let agreement_tests =
  List.map
    (fun src -> (src, `Quick, check_agreement src))
    agreement_programs

(* ------------------------------------------------------------------ *)
(* Property-based tests (QCheck)                                        *)
(* ------------------------------------------------------------------ *)

(* A tiny arithmetic expression generator producing both a Monkey source string
   and the integer it should evaluate to under OCaml semantics. We avoid
   division (to dodge division-by-zero) and keep magnitudes small. *)
let arith_gen =
  let open QCheck.Gen in
  sized
  @@ fix (fun self n ->
         if n <= 0 then map (fun i -> (string_of_int i, i)) (int_range 0 20)
         else
           oneof_weighted
             [
               (1, map (fun i -> (string_of_int i, i)) (int_range 0 20));
               ( 2,
                 oneof_list [ "+"; "-"; "*" ] >>= fun op ->
                 self (n / 2) >>= fun (sl, vl) ->
                 self (n / 2) >>= fun (sr, vr) ->
                 let v =
                   match op with
                   | "+" -> vl + vr
                   | "-" -> vl - vr
                   | "*" -> vl * vr
                   | _ -> assert false
                 in
                 return (Printf.sprintf "(%s %s %s)" sl op sr, v) );
             ])

let arith_arb = QCheck.make arith_gen ~print:(fun (s, v) -> Printf.sprintf "%s = %d" s v)

let prop_eval_matches_reference =
  QCheck.Test.make ~count:500 ~name:"evaluator matches integer reference"
    arith_arb (fun (src, expected) ->
      eval_tree src = string_of_int expected)

let prop_vm_matches_reference =
  QCheck.Test.make ~count:500 ~name:"vm matches integer reference"
    arith_arb (fun (src, expected) -> eval_vm src = string_of_int expected)

let prop_backends_agree =
  QCheck.Test.make ~count:500 ~name:"evaluator and vm agree" arith_arb
    (fun (src, _) -> eval_tree src = eval_vm src)

let prop_parser_roundtrip =
  QCheck.Test.make ~count:500 ~name:"parse . print . parse is stable"
    arith_arb (fun (src, _) ->
      match Monkey.Parser.parse src with
      | Error _ -> false
      | Ok prog1 -> (
          let printed = Monkey.Ast.string_of_program prog1 in
          match Monkey.Parser.parse printed with
          | Error _ -> false
          | Ok prog2 ->
              Monkey.Ast.string_of_program prog1
              = Monkey.Ast.string_of_program prog2))

let property_tests =
  List.map
    (QCheck_alcotest.to_alcotest ?verbose:None ?long:None ?rand:None)
    [
      prop_eval_matches_reference;
      prop_vm_matches_reference;
      prop_backends_agree;
      prop_parser_roundtrip;
    ]

(* ------------------------------------------------------------------ *)

let () =
  Alcotest.run "monkey"
    [
      ("evaluator", evaluator_tests);
      ("types", type_tests);
      ("cross-backend agreement", agreement_tests);
      ("properties", property_tests);
    ]
