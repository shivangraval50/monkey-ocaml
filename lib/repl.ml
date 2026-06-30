(** The read-eval-print loop.

    It supports several modes so the REPL doubles as a tool for inspecting every
    stage of the pipeline:

    - [eval] (default): tree-walking evaluator.
    - [vm]: compile to bytecode and run on the virtual machine.
    - [lex]: print the token stream.
    - [parse]: print the parsed AST (re-rendered).
    - [type]: run Hindley–Milner inference and print the inferred type.
    - [bytecode]: compile and print the disassembly.

    Meta-commands beginning with [:] switch modes. The evaluator REPL keeps one
    persistent {!Environment.t} across inputs so bindings accumulate, exactly as
    a user expects. *)

type mode = Eval | Vm | Lex | Parse | Type | Bytecode

let mode_name = function
  | Eval -> "eval"
  | Vm -> "vm"
  | Lex -> "lex"
  | Parse -> "parse"
  | Type -> "type"
  | Bytecode -> "bytecode"

let prompt = ">> "

let print_parse_errors errs =
  print_endline "  parser errors:";
  List.iter (fun e -> Printf.printf "    %s\n" e) errs

let handle_line (mode : mode) (env : Environment.t) (line : string) : unit =
  match mode with
  | Lex ->
      List.iter
        (fun t -> print_endline ("  " ^ Token.to_string t))
        (Lexer.tokenize line)
  | Parse -> (
      match Parser.parse line with
      | Ok prog -> print_endline (Ast.string_of_program prog)
      | Error errs -> print_parse_errors errs)
  | Type -> print_endline (Type_infer.infer_string line)
  | Bytecode -> (
      match Parser.parse line with
      | Error errs -> print_parse_errors errs
      | Ok prog -> (
          match Compiler.compile prog with
          | Error e -> Printf.printf "  compile error: %s\n" e
          | Ok bc -> print_string (Code.disassemble bc.Compiler.instructions)))
  | Vm -> print_endline (Vm.interpret line)
  | Eval -> (
      match Parser.parse line with
      | Error errs -> print_parse_errors errs
      | Ok prog ->
          let result = Evaluator.run prog env in
          print_endline (Object.inspect result))

let rec loop (mode : mode) (env : Environment.t) : unit =
  print_string prompt;
  flush stdout;
  match In_channel.input_line stdin with
  | None -> print_newline ()
  | Some line -> (
      let trimmed = String.trim line in
      match trimmed with
      | "" -> loop mode env
      | ":quit" | ":q" -> ()
      | ":eval" -> loop Eval env
      | ":vm" -> loop Vm env
      | ":lex" -> loop Lex env
      | ":parse" -> loop Parse env
      | ":type" -> loop Type env
      | ":bytecode" -> loop Bytecode env
      | ":help" ->
          print_endline
            "  commands: :eval :vm :lex :parse :type :bytecode :quit";
          loop mode env
      | _ ->
          handle_line mode env trimmed;
          loop mode env)

let start ?(mode = Eval) () : unit =
  Printf.printf "Monkey REPL (mode: %s). Type :help for commands.\n"
    (mode_name mode);
  loop mode (Environment.create ())
