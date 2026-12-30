(** RegExp bytecode instruction set — port of brimstone's instruction.rs.

    Instructions are stored as an array of int32 words. Each instruction has a
    one-word header containing the opcode in the low byte. Multi-word
    instructions pack operands in subsequent words. *)

(** Opcode enumeration *)
type opcode =
  | Literal  (** Consume code point (packed in upper 24 bits) *)
  | LiteralIgnoreCase  (** Consume code point with case folding *)
  | Wildcard  (** Consume any code point (dotAll mode) *)
  | WildcardNoNewline  (** Consume any non-newline code point *)
  | Jump  (** Unconditional jump: [opcode] [target] *)
  | Branch  (** Fork: [opcode] [first_target] [second_target] *)
  | Accept  (** Match succeeded *)
  | Fail  (** Force backtrack *)
  | MarkCapturePoint
      (** Record string position: [opcode] [capture_point_index] *)
  | ClearCapture  (** Reset capture: [opcode] [capture_point_index] *)
  | Progress  (** Epsilon-loop guard: [opcode] [progress_index] *)
  | Loop  (** Bounded loop: [opcode] [register] [max_iter] [end_target] *)
  | AssertStart  (** ^ *)
  | AssertEnd  (** $ *)
  | AssertStartOrNewline  (** ^ with multiline *)
  | AssertEndOrNewline  (** $ with multiline *)
  | WordBoundaryPrev  (** Move to previous for \b/\B check *)
  | AssertWordBoundary  (** \b *)
  | AssertNotWordBoundary  (** \B *)
  | BackReference
      (** Replay captured text: [opcode | ignore_case_flag] [group_index] *)
  | ConsumeIfTrue  (** Consume if compare register is true *)
  | ConsumeIfFalse  (** Consume if compare register is false *)
  | CompareEquals  (** Compare current == code point (packed upper 24 bits) *)
  | CompareBetween
      (** Compare current in [start, end]: [opcode | start_hi] [end_word] *)
  | Lookaround
      (** Start lookaround: [opcode | is_ahead | is_positive] [body_target] *)
  | UnicodePropertyTest
      (** Test Unicode property: [opcode | test_index]. Sets compare register if
          the current code point passes the property test at the given index in
          the compiled regexp's property_tests array. *)

(** Encode an opcode to its integer tag *)
let opcode_to_int = function
  | Literal -> 0
  | LiteralIgnoreCase -> 1
  | Wildcard -> 2
  | WildcardNoNewline -> 3
  | Jump -> 4
  | Branch -> 5
  | Accept -> 6
  | Fail -> 7
  | MarkCapturePoint -> 8
  | ClearCapture -> 9
  | Progress -> 10
  | Loop -> 11
  | AssertStart -> 12
  | AssertEnd -> 13
  | AssertStartOrNewline -> 14
  | AssertEndOrNewline -> 15
  | WordBoundaryPrev -> 16
  | AssertWordBoundary -> 17
  | AssertNotWordBoundary -> 18
  | BackReference -> 19
  | ConsumeIfTrue -> 20
  | ConsumeIfFalse -> 21
  | CompareEquals -> 22
  | CompareBetween -> 23
  | Lookaround -> 24
  | UnicodePropertyTest -> 25

let int_to_opcode = function
  | 0 -> Some Literal
  | 1 -> Some LiteralIgnoreCase
  | 2 -> Some Wildcard
  | 3 -> Some WildcardNoNewline
  | 4 -> Some Jump
  | 5 -> Some Branch
  | 6 -> Some Accept
  | 7 -> Some Fail
  | 8 -> Some MarkCapturePoint
  | 9 -> Some ClearCapture
  | 10 -> Some Progress
  | 11 -> Some Loop
  | 12 -> Some AssertStart
  | 13 -> Some AssertEnd
  | 14 -> Some AssertStartOrNewline
  | 15 -> Some AssertEndOrNewline
  | 16 -> Some WordBoundaryPrev
  | 17 -> Some AssertWordBoundary
  | 18 -> Some AssertNotWordBoundary
  | 19 -> Some BackReference
  | 20 -> Some ConsumeIfTrue
  | 21 -> Some ConsumeIfFalse
  | 22 -> Some CompareEquals
  | 23 -> Some CompareBetween
  | 24 -> Some Lookaround
  | 25 -> Some UnicodePropertyTest
  | _ -> None

(** Instruction size in words *)
let instruction_size = function
  | Literal | LiteralIgnoreCase -> 1
  | Wildcard | WildcardNoNewline -> 1
  | Jump -> 2
  | Branch -> 3
  | Accept | Fail -> 1
  | MarkCapturePoint | ClearCapture -> 2
  | Progress -> 2
  | Loop -> 4
  | AssertStart | AssertEnd -> 1
  | AssertStartOrNewline | AssertEndOrNewline -> 1
  | WordBoundaryPrev -> 1
  | AssertWordBoundary | AssertNotWordBoundary -> 1
  | BackReference -> 2
  | ConsumeIfTrue | ConsumeIfFalse -> 1
  | CompareEquals -> 1
  | CompareBetween -> 2
  | Lookaround -> 2
  | UnicodePropertyTest -> 1

(* ================================================================== *)
(* Encoding helpers                                                    *)
(* ================================================================== *)

(** Pack opcode (low 8 bits) + upper 24 bits into one int32 word. *)
let pack_op_u24 op u24 =
  ((u24 land 0xFFFFFF) lsl 8) lor (opcode_to_int op land 0xFF)

(** Pack opcode only. *)
let pack_op op = opcode_to_int op land 0xFF

(** Pack opcode + two u8 fields (bits 8..15 and 16..23). *)
let pack_op_u8_u8 op a b =
  ((b land 0xFF) lsl 16)
  lor ((a land 0xFF) lsl 8)
  lor (opcode_to_int op land 0xFF)

(** Extract opcode from word. *)
let decode_opcode w = int_to_opcode (w land 0xFF)

(** Extract upper 24 bits from word. *)
let decode_u24 w = (w lsr 8) land 0xFFFFFF

(** Extract byte at bit 8..15. *)
let decode_u8_a w = (w lsr 8) land 0xFF

(** Extract byte at bit 16..23. *)
let decode_u8_b w = (w lsr 16) land 0xFF

(* ================================================================== *)
(* Disassembler                                                        *)
(* ================================================================== *)

let disassemble (code : int array) =
  let buf = Buffer.create 256 in
  let i = ref 0 in
  while !i < Array.length code do
    let w = code.(!i) in
    let _op = decode_opcode w in
    match _op with
    | Some Literal ->
        Buffer.add_string buf
          (Printf.sprintf "%04d  Literal       U+%04X\n" !i (decode_u24 w));
        i := !i + 1
    | Some LiteralIgnoreCase ->
        Buffer.add_string buf
          (Printf.sprintf "%04d  LiteralIC     U+%04X\n" !i (decode_u24 w));
        i := !i + 1
    | Some Wildcard ->
        Buffer.add_string buf (Printf.sprintf "%04d  Wildcard\n" !i);
        i := !i + 1
    | Some WildcardNoNewline ->
        Buffer.add_string buf (Printf.sprintf "%04d  WildcardNoNL\n" !i);
        i := !i + 1
    | Some Jump ->
        Buffer.add_string buf
          (Printf.sprintf "%04d  Jump          %d\n" !i code.(!i + 1));
        i := !i + 2
    | Some Branch ->
        Buffer.add_string buf
          (Printf.sprintf "%04d  Branch        %d, %d\n" !i
             code.(!i + 1)
             code.(!i + 2));
        i := !i + 3
    | Some Accept ->
        Buffer.add_string buf (Printf.sprintf "%04d  Accept\n" !i);
        i := !i + 1
    | Some Fail ->
        Buffer.add_string buf (Printf.sprintf "%04d  Fail\n" !i);
        i := !i + 1
    | Some MarkCapturePoint ->
        Buffer.add_string buf
          (Printf.sprintf "%04d  MarkCapture   %d\n" !i code.(!i + 1));
        i := !i + 2
    | Some ClearCapture ->
        Buffer.add_string buf
          (Printf.sprintf "%04d  ClearCapture  %d\n" !i code.(!i + 1));
        i := !i + 2
    | Some Progress ->
        Buffer.add_string buf
          (Printf.sprintf "%04d  Progress      %d\n" !i code.(!i + 1));
        i := !i + 2
    | Some Loop ->
        Buffer.add_string buf
          (Printf.sprintf "%04d  Loop          reg=%d max=%d end=%d\n" !i
             code.(!i + 1)
             code.(!i + 2)
             code.(!i + 3));
        i := !i + 4
    | Some AssertStart ->
        Buffer.add_string buf (Printf.sprintf "%04d  AssertStart\n" !i);
        i := !i + 1
    | Some AssertEnd ->
        Buffer.add_string buf (Printf.sprintf "%04d  AssertEnd\n" !i);
        i := !i + 1
    | Some AssertStartOrNewline ->
        Buffer.add_string buf (Printf.sprintf "%04d  AssertStart/NL\n" !i);
        i := !i + 1
    | Some AssertEndOrNewline ->
        Buffer.add_string buf (Printf.sprintf "%04d  AssertEnd/NL\n" !i);
        i := !i + 1
    | Some WordBoundaryPrev ->
        Buffer.add_string buf (Printf.sprintf "%04d  WordBndPrev\n" !i);
        i := !i + 1
    | Some AssertWordBoundary ->
        Buffer.add_string buf (Printf.sprintf "%04d  AssertWordBnd\n" !i);
        i := !i + 1
    | Some AssertNotWordBoundary ->
        Buffer.add_string buf (Printf.sprintf "%04d  AssertNotWB\n" !i);
        i := !i + 1
    | Some BackReference ->
        Buffer.add_string buf
          (Printf.sprintf "%04d  BackRef       group=%d ic=%d\n" !i
             code.(!i + 1)
             (decode_u8_a w));
        i := !i + 2
    | Some ConsumeIfTrue ->
        Buffer.add_string buf (Printf.sprintf "%04d  ConsumeIfT\n" !i);
        i := !i + 1
    | Some ConsumeIfFalse ->
        Buffer.add_string buf (Printf.sprintf "%04d  ConsumeIfF\n" !i);
        i := !i + 1
    | Some CompareEquals ->
        Buffer.add_string buf
          (Printf.sprintf "%04d  CmpEq         U+%04X\n" !i (decode_u24 w));
        i := !i + 1
    | Some CompareBetween ->
        Buffer.add_string buf
          (Printf.sprintf "%04d  CmpBetween    U+%04X-U+%04X\n" !i
             (decode_u24 w)
             code.(!i + 1));
        i := !i + 2
    | Some Lookaround ->
        let is_ahead = decode_u8_a w in
        let is_positive = decode_u8_b w in
        Buffer.add_string buf
          (Printf.sprintf "%04d  Lookaround    ahead=%d pos=%d target=%d\n" !i
             is_ahead is_positive
             code.(!i + 1));
        i := !i + 2
    | Some UnicodePropertyTest ->
        Buffer.add_string buf
          (Printf.sprintf "%04d  UniPropTest   idx=%d\n" !i (decode_u24 w));
        i := !i + 1
    | None ->
        Buffer.add_string buf (Printf.sprintf "%04d  <unknown %d>\n" !i w);
        i := !i + 1
  done;
  Buffer.contents buf
