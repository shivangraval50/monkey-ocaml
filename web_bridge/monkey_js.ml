(** js_of_ocaml bridge: exposes the Monkey interpreter to JavaScript so the real
    OCaml implementation can run in the browser, client-side, with no server.

    Building this (see [dune] in this directory) produces a [.js] file that, when
    loaded in a page, attaches a [Monkey] object to [window] with these methods:

      Monkey.evalTree(src)  -> string   // tree-walking evaluator result
      Monkey.evalVm(src)    -> string   // bytecode VM result
      Monkey.inferType(src) -> string   // Hindley-Milner inferred type
      Monkey.tokens(src)    -> string   // token stream, newline-separated
      Monkey.ast(src)       -> string   // parsed AST, re-rendered
      Monkey.bytecode(src)  -> string   // bytecode disassembly

    The website ships with a TypeScript mirror of the interpreter so the live
    demo works immediately; once you have built this file, swap the TS calls for
    these to run the genuine OCaml. The function signatures are intentionally
    identical to make that swap a one-line change per call site.

    [puts] output is captured via {!Monkey.Builtins.output_buffer} and prepended
    to the result, so programs that print show their output in the REPL. *)

open Js_of_ocaml

let with_captured_output (f : unit -> string) : string =
  let buf = Buffer.create 64 in
  Monkey.Builtins.output_buffer := Some buf;
  let result = f () in
  Monkey.Builtins.output_buffer := None;
  let printed = Buffer.contents buf in
  if String.length printed = 0 then result else printed ^ result

let eval_tree src =
  with_captured_output (fun () ->
      match Monkey.Parser.parse src with
      | Ok prog ->
          Monkey.Object.inspect
            (Monkey.Evaluator.run prog (Monkey.Environment.create ()))
      | Error errs -> "parse error: " ^ String.concat "; " errs)

let eval_vm src = with_captured_output (fun () -> Monkey.Vm.interpret src)

let infer_type src = Monkey.Type_infer.infer_string src

let tokens src =
  Monkey.Lexer.tokenize src
  |> List.map Monkey.Token.to_string
  |> String.concat "\n"

let ast src =
  match Monkey.Parser.parse src with
  | Ok prog -> Monkey.Ast.string_of_program prog
  | Error errs -> "parse error: " ^ String.concat "; " errs

let bytecode src =
  match Monkey.Parser.parse src with
  | Error errs -> "parse error: " ^ String.concat "; " errs
  | Ok prog -> (
      match Monkey.Compiler.compile prog with
      | Error e -> "compile error: " ^ e
      | Ok bc -> Monkey.Code.disassemble bc.Monkey.Compiler.instructions)

let () =
  Js.export "Monkey"
    (object%js
       method evalTree src = Js.string (eval_tree (Js.to_string src))
       method evalVm src = Js.string (eval_vm (Js.to_string src))
       method inferType src = Js.string (infer_type (Js.to_string src))
       method tokens src = Js.string (tokens (Js.to_string src))
       method ast src = Js.string (ast (Js.to_string src))
       method bytecode src = Js.string (bytecode (Js.to_string src))
    end)
