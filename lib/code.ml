(** The bytecode instruction set.

    The second half of the project moves from a tree-walking interpreter to a
    {b bytecode compiler + virtual machine}. Instead of re-walking the AST on
    every evaluation, the compiler lowers the AST {e once} into a flat array of
    instructions plus a constant pool, and a stack-based VM executes those
    instructions in a tight loop. This is faster (no repeated tree traversal,
    better locality) and demonstrates understanding of the whole
    interpreter-to-compiler spectrum.

    Each instruction is an opcode byte optionally followed by operands. Operands
    are encoded big-endian; the width of each operand is fixed per opcode and
    described by {!definition}. We keep the encoding explicit (rather than using
    a variant array directly) so the VM resembles a real bytecode machine and so
    instructions can be serialized. *)

type opcode =
  | OpConstant  (** push constant pool[operand] *)
  | OpPop  (** discard top of stack (end of an expression statement) *)
  | OpAdd
  | OpSub
  | OpMul
  | OpDiv
  | OpTrue
  | OpFalse
  | OpNull
  | OpEqual
  | OpNotEqual
  | OpGreaterThan  (** less-than is compiled by swapping operands *)
  | OpMinus  (** prefix negation *)
  | OpBang  (** prefix not *)
  | OpJumpNotTruthy  (** conditional jump, operand = target offset *)
  | OpJump  (** unconditional jump *)
  | OpGetGlobal
  | OpSetGlobal
  | OpGetLocal
  | OpSetLocal
  | OpGetBuiltin
  | OpArray  (** operand = number of elements to gather from the stack *)
  | OpHash  (** operand = number of keys+values *)
  | OpIndex
  | OpCall  (** operand = number of arguments *)
  | OpReturnValue  (** return with the value on top of the stack *)
  | OpReturn  (** return with no explicit value (null) *)
  | OpClosure  (** operand1 = const index of fn, operand2 = #free vars *)
  | OpGetFree  (** read a captured free variable *)

(* Opcodes are stored as bytes; this fixes the byte value of each. *)
let byte_of_opcode = function
  | OpConstant -> 0
  | OpPop -> 1
  | OpAdd -> 2
  | OpSub -> 3
  | OpMul -> 4
  | OpDiv -> 5
  | OpTrue -> 6
  | OpFalse -> 7
  | OpNull -> 8
  | OpEqual -> 9
  | OpNotEqual -> 10
  | OpGreaterThan -> 11
  | OpMinus -> 12
  | OpBang -> 13
  | OpJumpNotTruthy -> 14
  | OpJump -> 15
  | OpGetGlobal -> 16
  | OpSetGlobal -> 17
  | OpGetLocal -> 18
  | OpSetLocal -> 19
  | OpGetBuiltin -> 20
  | OpArray -> 21
  | OpHash -> 22
  | OpIndex -> 23
  | OpCall -> 24
  | OpReturnValue -> 25
  | OpReturn -> 26
  | OpClosure -> 27
  | OpGetFree -> 28

let opcode_of_byte = function
  | 0 -> OpConstant
  | 1 -> OpPop
  | 2 -> OpAdd
  | 3 -> OpSub
  | 4 -> OpMul
  | 5 -> OpDiv
  | 6 -> OpTrue
  | 7 -> OpFalse
  | 8 -> OpNull
  | 9 -> OpEqual
  | 10 -> OpNotEqual
  | 11 -> OpGreaterThan
  | 12 -> OpMinus
  | 13 -> OpBang
  | 14 -> OpJumpNotTruthy
  | 15 -> OpJump
  | 16 -> OpGetGlobal
  | 17 -> OpSetGlobal
  | 18 -> OpGetLocal
  | 19 -> OpSetLocal
  | 20 -> OpGetBuiltin
  | 21 -> OpArray
  | 22 -> OpHash
  | 23 -> OpIndex
  | 24 -> OpCall
  | 25 -> OpReturnValue
  | 26 -> OpReturn
  | 27 -> OpClosure
  | 28 -> OpGetFree
  | b -> failwith (Printf.sprintf "unknown opcode byte: %d" b)

let name_of_opcode = function
  | OpConstant -> "OpConstant"
  | OpPop -> "OpPop"
  | OpAdd -> "OpAdd"
  | OpSub -> "OpSub"
  | OpMul -> "OpMul"
  | OpDiv -> "OpDiv"
  | OpTrue -> "OpTrue"
  | OpFalse -> "OpFalse"
  | OpNull -> "OpNull"
  | OpEqual -> "OpEqual"
  | OpNotEqual -> "OpNotEqual"
  | OpGreaterThan -> "OpGreaterThan"
  | OpMinus -> "OpMinus"
  | OpBang -> "OpBang"
  | OpJumpNotTruthy -> "OpJumpNotTruthy"
  | OpJump -> "OpJump"
  | OpGetGlobal -> "OpGetGlobal"
  | OpSetGlobal -> "OpSetGlobal"
  | OpGetLocal -> "OpGetLocal"
  | OpSetLocal -> "OpSetLocal"
  | OpGetBuiltin -> "OpGetBuiltin"
  | OpArray -> "OpArray"
  | OpHash -> "OpHash"
  | OpIndex -> "OpIndex"
  | OpCall -> "OpCall"
  | OpReturnValue -> "OpReturnValue"
  | OpReturn -> "OpReturn"
  | OpClosure -> "OpClosure"
  | OpGetFree -> "OpGetFree"

(** Operand widths (in bytes) for each opcode. The empty list means the opcode
    takes no operands. *)
let operand_widths = function
  | OpConstant | OpJump | OpJumpNotTruthy | OpGetGlobal | OpSetGlobal -> [ 2 ]
  | OpGetLocal | OpSetLocal | OpGetBuiltin | OpArray | OpHash | OpCall
  | OpGetFree ->
      [ 1 ]
  | OpClosure -> [ 2; 1 ]
  | _ -> []

(* Instructions are a byte sequence. We use Bytes during construction and a
   final immutable string-like view for execution. *)
type instructions = bytes

let make (op : opcode) (operands : int list) : bytes =
  let widths = operand_widths op in
  let total = 1 + List.fold_left ( + ) 0 widths in
  let buf = Bytes.create total in
  Bytes.set_uint8 buf 0 (byte_of_opcode op);
  let offset = ref 1 in
  List.iter2
    (fun operand width ->
      (match width with
       | 2 -> Bytes.set_uint16_be buf !offset operand
       | 1 -> Bytes.set_uint8 buf !offset operand
       | _ -> failwith "unsupported operand width");
      offset := !offset + width)
    operands widths;
  buf

(** Read operands starting at [offset] (just past the opcode byte). Returns the
    operands and the number of bytes read. *)
let read_operands (op : opcode) (ins : instructions) (offset : int) :
    int list * int =
  let widths = operand_widths op in
  let pos = ref offset in
  let operands =
    List.map
      (fun width ->
        let v =
          match width with
          | 2 -> Bytes.get_uint16_be ins !pos
          | 1 -> Bytes.get_uint8 ins !pos
          | _ -> failwith "unsupported operand width"
        in
        pos := !pos + width;
        v)
      widths
  in
  (operands, !pos - offset)

(** Disassemble instructions into a human-readable listing. Invaluable for
    debugging the compiler and for showing, in the writeup, exactly what code
    each construct lowers to. *)
let disassemble (ins : instructions) : string =
  let buf = Buffer.create 256 in
  let i = ref 0 in
  let len = Bytes.length ins in
  while !i < len do
    let op = opcode_of_byte (Bytes.get_uint8 ins !i) in
    let operands, read = read_operands op ins (!i + 1) in
    let operand_str =
      match operands with [] -> "" | os -> " " ^ String.concat " " (List.map string_of_int os)
    in
    Buffer.add_string buf
      (Printf.sprintf "%04d %s%s\n" !i (name_of_opcode op) operand_str);
    i := !i + 1 + read
  done;
  Buffer.contents buf

let%expect_test "make encodes operands big-endian" =
  let ins = make OpConstant [ 65534 ] in
  Printf.printf "%d %d %d" (Bytes.get_uint8 ins 0) (Bytes.get_uint8 ins 1)
    (Bytes.get_uint8 ins 2);
  [%expect {| 0 255 254 |}]

let%expect_test "disassemble a small program" =
  let ins =
    Bytes.concat Bytes.empty
      [ make OpConstant [ 1 ]; make OpConstant [ 2 ]; make OpAdd []; make OpPop [] ]
  in
  print_string (disassemble ins);
  [%expect
    {|
    0000 OpConstant 1
    0003 OpConstant 2
    0006 OpAdd
    0007 OpPop |}]
