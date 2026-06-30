(** Command-line entry point for the Monkey interpreter.

    Usage:
      monkey                 start the REPL (tree-walking evaluator)
      monkey --vm            start the REPL backed by the bytecode VM
      monkey run FILE        execute a .monkey source file (VM backend)
      monkey eval FILE       execute a file with the tree-walking evaluator
      monkey type FILE       print the inferred type of a file
      monkey bytecode FILE   print the disassembly of a file *)

let read_file path =
  let ic = open_in_bin path in
  let n = in_channel_length ic in
  let s = really_input_string ic n in
  close_in ic;
  s

let run_file_vm path =
  let src = read_file path in
  print_endline (Monkey.Vm.interpret src)

let eval_file path =
  let src = read_file path in
  match Monkey.Parser.parse src with
  | Error errs -> List.iter prerr_endline errs
  | Ok prog ->
      let result = Monkey.Evaluator.run prog (Monkey.Environment.create ()) in
      print_endline (Monkey.Object.inspect result)

let type_file path =
  print_endline (Monkey.Type_infer.infer_string (read_file path))

let bytecode_file path =
  let src = read_file path in
  match Monkey.Parser.parse src with
  | Error errs -> List.iter prerr_endline errs
  | Ok prog -> (
      match Monkey.Compiler.compile prog with
      | Error e -> prerr_endline ("compile error: " ^ e)
      | Ok bc -> print_string (Monkey.Code.disassemble bc.Monkey.Compiler.instructions))

let () =
  match Array.to_list Sys.argv with
  | _ :: "--vm" :: _ -> Monkey.Repl.start ~mode:Monkey.Repl.Vm ()
  | [ _ ] -> Monkey.Repl.start ()
  | [ _; "run"; path ] -> run_file_vm path
  | [ _; "eval"; path ] -> eval_file path
  | [ _; "type"; path ] -> type_file path
  | [ _; "bytecode"; path ] -> bytecode_file path
  | _ ->
      prerr_endline
        "usage: monkey [--vm] | monkey (run|eval|type|bytecode) FILE";
      exit 1
