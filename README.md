# Monkey, in OCaml

A complete implementation of the **Monkey** programming language — from raw source text all the way to a bytecode virtual machine — written in OCaml. Monkey is the language from Thorsten Ball's *Writing an Interpreter in Go* and *Writing a Compiler in Go*; this is an independent OCaml implementation that takes both halves and adds a **Hindley–Milner type inferencer** and an **instrumented mark-sweep garbage collector**.

It exists to demonstrate, end to end, how a programming language is implemented: lexing, parsing, evaluation, type inference, compilation, and virtual-machine execution — each stage as a small, readable, individually testable module.

## What's inside

| Stage | Module | What it does |
|------|--------|--------------|
| Lexer | `lib/lexer.ml` | Hand-written scanner with line/column tracking |
| Parser | `lib/parser.ml` | Pratt (top-down operator-precedence) expression parser + recursive-descent statements |
| AST | `lib/ast.ml` | Variant-typed syntax tree with a faithful unparser |
| Evaluator | `lib/evaluator.ml` | Tree-walking interpreter with closures and lexical scope |
| Type inference | `lib/type_infer.ml` | Hindley–Milner Algorithm W: union-find unification, let-polymorphism, level-based generalization, occurs check |
| Bytecode | `lib/code.ml` | Instruction set, encoder/decoder, disassembler |
| Compiler | `lib/compiler.ml` | Lowers the AST to bytecode; back-patched jumps, scopes, closures |
| Virtual machine | `lib/vm.ml` | Stack VM with call frames, globals/locals, first-class closures |
| Garbage collector | `lib/gc_monkey.ml` | Educational mark-sweep collector over an explicit managed heap |
| REPL | `lib/repl.ml` | Interactive loop with per-stage inspection modes |

Two complete execution backends — the tree-walking **evaluator** and the bytecode **VM** — implement the same language semantics, and the test suite continuously checks that they agree.

## Quick start

Requires OCaml ≥ 4.14 and [opam](https://opam.ocaml.org/) with [dune](https://dune.build/).

```bash
opam install . --deps-only --with-test   # alcotest, qcheck, ppx_expect
dune build
dune runtest                             # inline expect tests + integration suite
dune exec bin/main.exe                   # start the REPL
```

### The REPL

```
$ dune exec bin/main.exe
Monkey REPL (mode: eval). Type :help for commands.
>> let double = fn(x) { x * 2 };
null
>> double(21)
42
>> :type
>> fn(f, x) { f(x) }
('a -> 'b) -> 'a -> 'b
>> :bytecode
>> 1 + 2
0000 OpConstant 0
0003 OpConstant 1
0006 OpAdd
0007 OpPop
```

The mode commands — `:eval`, `:vm`, `:lex`, `:parse`, `:type`, `:bytecode` — let you watch the same input flow through each stage of the pipeline.

### Running a file

```bash
dune exec bin/main.exe -- run examples/tour.monkey     # bytecode VM
dune exec bin/main.exe -- eval examples/tour.monkey    # tree-walking
dune exec bin/main.exe -- type examples/tour.monkey    # inferred type
dune exec bin/main.exe -- bytecode examples/tour.monkey
```

## The language

Monkey is a small, C-flavoured, expression-oriented language with first-class functions and closures:

```monkey
let fib = fn(n) {
  if (n < 2) { n } else { fib(n - 1) + fib(n - 2) }
};

let map = fn(arr, f) {
  let iter = fn(arr, acc) {
    if (len(arr) == 0) { acc }
    else { iter(rest(arr), push(acc, f(first(arr)))) }
  };
  iter(arr, []);
};

map([1, 2, 3, 4], fn(x) { x * x });   // [1, 4, 9, 16]
```

Integers, booleans, strings, arrays, and hashes; `let` bindings; `if`/`else` as an expression; `fn` literals that close over their environment; and the builtins `len`, `first`, `last`, `rest`, `push`, `puts`.

## Design notes

A few decisions worth calling out, because they are the points an implementation either gets right or quietly gets wrong:

- **Closures capture the defining environment, not the calling one.** Applying a function runs its body in a fresh scope linked to the environment captured when the `fn` literal was evaluated — lexical, not dynamic, scope. In the compiled backend the same idea appears as *free variables*: the symbol table promotes an enclosing binding to a free variable, and `OpClosure` captures it at runtime.

- **Errors and `return` are values, not exceptions.** The evaluator propagates `Object.Error` and `Object.Return_value` by short-circuiting, so control flow stays explicit and `return` can unwind through nested blocks while stopping at the function boundary.

- **Type inference uses the level/rank trick.** Generalization decides which type variables to quantify by comparing each variable's *level* (binder depth at creation) against the current level, instead of scanning the environment for free variables. This is what makes `let id = fn(x) { x }` usable at `int` and `bool` in the same program while keeping inference near-linear.

- **`a < b` compiles to `b > a`.** The VM has only `OpGreaterThan`, and the compiler swaps operands for `<`. Smaller instruction set, same semantics.

- **The garbage collector is deliberately educational.** OCaml already manages memory, so this GC does not replace it; it manages an *explicit* heap of Monkey objects to demonstrate mark-and-sweep reachability tracing from real VM roots (stack, globals, closure free variables), with live statistics. See the module header in `lib/gc_monkey.ml` for the full, honest framing.

## Testing

Two layers:

- **Inline `[%expect_test]` blocks** in every module (run by `dune runtest`) pin down each stage's behaviour next to the code it tests.
- **An integration + property suite** (`test/test_monkey.ml`) using Alcotest and QCheck:
  - *cross-backend agreement*: a battery of programs must evaluate identically under the tree-walker and the VM;
  - *property tests*: randomly generated arithmetic expressions are checked against a reference evaluation in both backends, and the parser is checked for print/re-parse stability.

```bash
dune runtest
```

## Benchmarks

```bash
dune exec bench/bench.exe
```

Runs Fibonacci, a recursive summation, and array construction through both backends and reports the VM's speedup over the tree-walker. (The harness is a simple wall-clock timer to keep dependencies minimal; swap in `core_bench` for rigorous statistics — a one-line dune change.)

## Running in the browser

`web_bridge/` compiles the **real OCaml interpreter** to JavaScript with [js_of_ocaml](https://ocsigen.org/js_of_ocaml/), exposing `evalTree`, `evalVm`, `inferType`, `tokens`, `ast`, and `bytecode` on a global `Monkey` object:

```bash
opam install js_of_ocaml js_of_ocaml-ppx
dune build web_bridge/monkey_js.bc.js --profile release
# -> _build/default/web_bridge/monkey_js.bc.js
```

This is what lets the companion website run Monkey entirely client-side, with no server.

## Project layout

```
monkey-ocaml/
├── lib/            core library: every stage of the pipeline
├── bin/            command-line entry point (REPL + file runners)
├── test/           alcotest + qcheck integration and property tests
├── bench/          tree-walker vs. bytecode-VM benchmarks
├── web_bridge/     js_of_ocaml bridge for in-browser execution
├── examples/       sample Monkey programs
└── .github/        CI (builds + tests on Linux and macOS, OCaml 4.14 & 5.1)
```

## Acknowledgements

The Monkey language and the overall staging are due to Thorsten Ball's *Writing an Interpreter in Go* and *Writing a Compiler in Go*. The type inferencer and garbage collector are additions beyond those books; the implementation throughout is original OCaml.

## License

MIT — see [LICENSE](LICENSE).

> **Note on the VM and deep recursion.** The bytecode VM uses a fixed-size
> operand stack and does not perform tail-call optimization, so very deep
> non-tail recursion (thousands of frames) can exhaust its stack where the
> tree-walking evaluator — which borrows OCaml's much larger call stack —
> succeeds. This is a deliberate simplicity tradeoff in the VM design; the
> benchmark depths stay within the VM's comfortable range so both backends
> compute identical results.
