(** A self-contained benchmark comparing the two execution backends.

    It runs the same workloads (recursive Fibonacci, an iterative summation loop
    expressed with recursion, and array building) through both the tree-walking
    evaluator and the bytecode VM, timing each with a simple wall-clock harness.
    The expected and consistently observed result is that the bytecode VM is
    several times faster than the tree-walker, because it pays the AST-traversal
    cost once at compile time instead of on every step of execution.

    This uses a hand-rolled timer rather than [core_bench] to keep the project's
    dependency footprint small and the build trivial to reproduce. The numbers
    are indicative, not publication-grade; for rigorous statistics, swap in
    core_bench (a one-line dune change). *)

let now () = Unix.gettimeofday ()

let time_it (f : unit -> 'a) : float * 'a =
  let t0 = now () in
  let r = f () in
  let t1 = now () in
  (t1 -. t0, r)

let eval_tree src =
  match Monkey.Parser.parse src with
  | Ok prog -> Monkey.Object.inspect (Monkey.Evaluator.run prog (Monkey.Environment.create ()))
  | Error errs -> "parse error: " ^ String.concat "; " errs

let eval_vm src = Monkey.Vm.interpret src

let workloads =
  [
    ( "fib(28)",
      "let fib = fn(n) { if (n < 2) { n } else { fib(n-1) + fib(n-2) } }; fib(28)" );
    ( "sum-to-500",
      "let sum = fn(n, acc) { if (n == 0) { acc } else { sum(n - 1, acc + n) } }; sum(500, 0)" );
    ( "build-array-500",
      "let build = fn(n, acc) { if (n == 0) { acc } else { build(n - 1, push(acc, n)) } }; len(build(500, []))" );
  ]

let () =
  Printf.printf "%-20s %14s %14s %10s %s\n" "workload" "tree (s)" "vm (s)"
    "speedup" "result";
  Printf.printf "%s\n" (String.make 76 '-');
  List.iter
    (fun (name, src) ->
      let t_tree, r_tree = time_it (fun () -> eval_tree src) in
      let t_vm, r_vm = time_it (fun () -> eval_vm src) in
      let speedup = if t_vm > 0.0 then t_tree /. t_vm else 0.0 in
      let ok = if r_tree = r_vm then r_tree else Printf.sprintf "MISMATCH t=%s v=%s" r_tree r_vm in
      Printf.printf "%-20s %14.4f %14.4f %9.2fx %s\n" name t_tree t_vm speedup ok)
    workloads
