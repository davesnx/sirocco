(** RegExp backtracking bytecode interpreter — port of brimstone's matcher.rs.

    Classic backtracking NFA-style execution. The matcher maintains:
    - An instruction pointer into the bytecode
    - A string position (index into the input string)
    - A backtrack stack of undo records
    - Capture point registers (string indices for each capture boundary)
    - Progress point registers (epsilon-loop guards)
    - Loop iteration registers (for bounded quantifiers)
    - A compare register (for character class comparisons)
    - A word boundary register (for \b/\B assertions) *)

open Base
open Regexp_instruction

type capture = { cap_start : int; cap_end : int }
(** A single capture group match: [start, end) *)

type match_result = {
  captures : capture option array;
      (** Index 0 = entire match, 1..n = capture groups *)
}
(** Full match result *)

(** Sentinel for unset capture points *)
let empty_index = -1

(** Backtrack stack entry *)
type backtrack_entry =
  | RestoreState of { bt_instruction : int; bt_string_pos : int }
  | CapturePoint of { bt_capture_index : int; bt_old_value : int }
  | ProgressPoint of { bt_progress_index : int; bt_old_value : int }
  | LoopRegister of { bt_loop_index : int; bt_old_value : int }
  | RestoreBacktrackStack of int  (** Restore backtrack stack to this size *)

type engine = {
  code : int array;
  input : int array;  (** Input as code point array *)
  mutable ip : int;  (** Instruction pointer *)
  mutable sp : int;  (** String position (code point index) *)
  mutable forward : bool;  (** Current direction *)
  backtrack_stack : backtrack_entry Queue.t;
      (** Using a list-based stack here *)
  capture_points : int array;
  progress_points : int array;
  loop_registers : int array;
  mutable compare_reg : bool;
  mutable word_boundary_reg : bool;
  mutable bt_stack_base : int;
}
(** Matcher engine state *)

(* We implement the backtrack stack as a resizable array for efficiency *)
type bt_stack = { mutable entries : backtrack_entry array; mutable len : int }

let bt_create () =
  { entries = Array.create ~len:16 (RestoreBacktrackStack 0); len = 0 }

let bt_push s entry =
  if s.len >= Array.length s.entries then (
    let new_arr = Array.create ~len:(s.len * 2) (RestoreBacktrackStack 0) in
    Array.blit ~src:s.entries ~src_pos:0 ~dst:new_arr ~dst_pos:0 ~len:s.len;
    s.entries <- new_arr);
  s.entries.(s.len) <- entry;
  s.len <- s.len + 1

let bt_pop s =
  if s.len = 0 then None
  else (
    s.len <- s.len - 1;
    Some s.entries.(s.len))

type matcher = {
  code : int array;
  input : int array;
  input_len : int;
  mutable ip : int;
  mutable sp : int;
  mutable forward : bool;
  bt : bt_stack;
  capture_points : int array;
  progress_points : int array;
  loop_registers : int array;
  mutable compare_reg : bool;
  mutable word_boundary_reg : bool;
  mutable bt_base : int;
  property_tests : (Uchar.t -> bool) array;
      (** Unicode property test functions for \p{} escapes *)
  capture_mode : capture_mode;
}
(** Matcher engine using imperative backtrack stack *)

and capture_mode = Capture_all | Capture_full_match_only | Capture_none

let is_newline cp =
  cp = 0x000A (* \n *) || cp = 0x000D (* \r *)
  || cp = 0x2028 (* line separator *)
  || cp = 0x2029 (* paragraph separator *)

(** String to code point array — simple: each char is a code point for now.
    TODO: Handle UTF-16 surrogates / full Unicode properly *)
let string_to_codepoints (s : string) : int array =
  let len = String.length s in
  Array.init len ~f:(fun i -> Char.to_int (String.get s i))

let create_matcher ?(capture_mode = Capture_all) (compiled : Compiled_regexp.t)
    (input_cps : int array) (start_index : int) : matcher =
  let num_capture_points =
    match capture_mode with
    | Capture_all -> (compiled.num_capture_groups + 1) * 2
    | Capture_full_match_only -> 2
    | Capture_none -> 0
  in
  {
    code = compiled.instructions;
    input = input_cps;
    input_len = Array.length input_cps;
    ip = 0;
    sp = start_index;
    forward = true;
    bt = bt_create ();
    capture_points = Array.create ~len:num_capture_points empty_index;
    progress_points = Array.create ~len:compiled.num_progress_points empty_index;
    loop_registers = Array.create ~len:compiled.num_loop_registers 0;
    compare_reg = false;
    word_boundary_reg = false;
    bt_base = 0;
    property_tests = compiled.property_tests;
    capture_mode;
  }

(* ================================================================== *)
(* Backtracking                                                         *)
(* ================================================================== *)

let push_restore m ip =
  bt_push m.bt (RestoreState { bt_instruction = ip; bt_string_pos = m.sp })

let push_capture m idx value =
  let should_capture =
    match m.capture_mode with
    | Capture_all -> true
    | Capture_full_match_only -> idx < 2
    | Capture_none -> false
  in
  if should_capture then (
    let old = m.capture_points.(idx) in
    bt_push m.bt (CapturePoint { bt_capture_index = idx; bt_old_value = old });
    m.capture_points.(idx) <- value)

let push_progress m idx value =
  let old = m.progress_points.(idx) in
  bt_push m.bt (ProgressPoint { bt_progress_index = idx; bt_old_value = old });
  m.progress_points.(idx) <- value

let push_loop m idx value =
  let old = m.loop_registers.(idx) in
  bt_push m.bt (LoopRegister { bt_loop_index = idx; bt_old_value = old });
  m.loop_registers.(idx) <- value

(** Backtrack to the most recent RestoreState entry, undoing any register
    changes along the way. Returns false if stack is exhausted. *)
let rec backtrack m : bool =
  if m.bt.len <= m.bt_base then false
  else
    match bt_pop m.bt with
    | None -> false
    | Some (RestoreState r) ->
        m.ip <- r.bt_instruction;
        m.sp <- r.bt_string_pos;
        true
    | Some (CapturePoint r) ->
        m.capture_points.(r.bt_capture_index) <- r.bt_old_value;
        backtrack m
    | Some (ProgressPoint r) ->
        m.progress_points.(r.bt_progress_index) <- r.bt_old_value;
        backtrack m
    | Some (LoopRegister r) ->
        m.loop_registers.(r.bt_loop_index) <- r.bt_old_value;
        backtrack m
    | Some (RestoreBacktrackStack target_size) ->
        backtrack_to_size m target_size;
        backtrack m

and backtrack_to_size m target_size =
  while m.bt.len > target_size do
    match bt_pop m.bt with
    | None -> ()
    | Some (CapturePoint r) ->
        m.capture_points.(r.bt_capture_index) <- r.bt_old_value
    | Some (ProgressPoint r) ->
        m.progress_points.(r.bt_progress_index) <- r.bt_old_value
    | Some (LoopRegister r) ->
        m.loop_registers.(r.bt_loop_index) <- r.bt_old_value
    | Some (RestoreState _ | RestoreBacktrackStack _) -> ()
  done

(* ================================================================== *)
(* Code point access                                                    *)
(* ================================================================== *)

(** Current code point at string position. Returns -1 at boundaries. *)
let current_cp m =
  if m.forward then
    if m.sp < 0 || m.sp >= m.input_len then -1 else m.input.(m.sp)
  else if
    (* Backward: sp points to the char *before* current read position *)
    m.sp <= 0 || m.sp > m.input_len
  then -1
  else m.input.(m.sp - 1)

let has_current m =
  if m.forward then m.sp >= 0 && m.sp < m.input_len
  else m.sp > 0 && m.sp <= m.input_len

let advance_cp m = if m.forward then m.sp <- m.sp + 1 else m.sp <- m.sp - 1

(** For word boundary: look at the code point before the current position *)
let cp_before_current m =
  if m.forward then if m.sp > 0 then m.input.(m.sp - 1) else -1
  else if m.sp < m.input_len then m.input.(m.sp)
  else -1

(** For word boundary: look at the code point after the current position *)
let cp_after_current m =
  if m.forward then if m.sp < m.input_len then m.input.(m.sp) else -1
  else if m.sp > 0 then m.input.(m.sp - 1)
  else -1

(* ================================================================== *)
(* Execute bytecode                                                     *)
(* ================================================================== *)

(** Execute the bytecode. Returns true on match, false on failure. *)
let rec execute m : bool =
  if m.ip >= Array.length m.code then false
  else
    let w = m.code.(m.ip) in
    let op = decode_opcode w in
    match op with
    | Some Accept -> true
    | Some Fail -> if backtrack m then execute m else false
    | Some Literal ->
        let cp = decode_u24 w in
        if has_current m && current_cp m = cp then (
          advance_cp m;
          m.ip <- m.ip + 1;
          execute m)
        else if backtrack m then execute m
        else false
    | Some LiteralIgnoreCase ->
        let cp = decode_u24 w in
        if has_current m then
          let cur = current_cp m in
          (* Simple ASCII case folding *)
          let eq =
            cur = cp
            || cur < 128 && cp < 128
               && Char.equal
                    (Char.lowercase (Char.unsafe_of_int cur))
                    (Char.lowercase (Char.unsafe_of_int cp))
          in
          if eq then (
            advance_cp m;
            m.ip <- m.ip + 1;
            execute m)
          else if backtrack m then execute m
          else false
        else if backtrack m then execute m
        else false
    | Some Wildcard ->
        if has_current m then (
          advance_cp m;
          m.ip <- m.ip + 1;
          execute m)
        else if backtrack m then execute m
        else false
    | Some WildcardNoNewline ->
        if has_current m && not (is_newline (current_cp m)) then (
          advance_cp m;
          m.ip <- m.ip + 1;
          execute m)
        else if backtrack m then execute m
        else false
    | Some Jump ->
        m.ip <- m.code.(m.ip + 1);
        execute m
    | Some Branch ->
        let first = m.code.(m.ip + 1) in
        let second = m.code.(m.ip + 2) in
        push_restore m second;
        m.ip <- first;
        execute m
    | Some MarkCapturePoint ->
        let idx = m.code.(m.ip + 1) in
        push_capture m idx m.sp;
        m.ip <- m.ip + 2;
        execute m
    | Some ClearCapture ->
        let group_idx = m.code.(m.ip + 1) in
        (* Clear the end capture point *)
        let cap_point_idx = (group_idx * 2) + 1 in
        push_capture m cap_point_idx empty_index;
        m.ip <- m.ip + 2;
        execute m
    | Some Progress ->
        let prog_idx = m.code.(m.ip + 1) in
        if m.progress_points.(prog_idx) <> m.sp then (
          push_progress m prog_idx m.sp;
          m.ip <- m.ip + 2;
          execute m)
        else if backtrack m then execute m
        else false
    | Some Loop ->
        let reg_idx = m.code.(m.ip + 1) in
        let max_val = m.code.(m.ip + 2) in
        let end_target = m.code.(m.ip + 3) in
        let cur_val = m.loop_registers.(reg_idx) in
        if cur_val < max_val then (
          push_loop m reg_idx (cur_val + 1);
          m.ip <- m.ip + 4;
          execute m)
        else (
          push_loop m reg_idx 0;
          m.ip <- end_target;
          execute m)
    | Some AssertStart ->
        if m.sp = 0 then (
          m.ip <- m.ip + 1;
          execute m)
        else if backtrack m then execute m
        else false
    | Some AssertEnd ->
        if m.sp >= m.input_len then (
          m.ip <- m.ip + 1;
          execute m)
        else if backtrack m then execute m
        else false
    | Some AssertStartOrNewline ->
        if m.sp = 0 || (m.sp > 0 && is_newline m.input.(m.sp - 1)) then (
          m.ip <- m.ip + 1;
          execute m)
        else if backtrack m then execute m
        else false
    | Some AssertEndOrNewline ->
        if m.sp >= m.input_len || is_newline m.input.(m.sp) then (
          m.ip <- m.ip + 1;
          execute m)
        else if backtrack m then execute m
        else false
    | Some WordBoundaryPrev ->
        (* Save current compare register as word boundary register *)
        m.word_boundary_reg <- m.compare_reg;
        (* Move to "previous" position: read code point on other side.
           In forward mode: first comparison checked input[sp] (after pos).
           Now we need to check input[sp-1] (before pos).
           We do this by temporarily shifting sp back by 1 so current_cp
           reads the previous character. *)
        if m.forward then m.sp <- m.sp - 1 else m.sp <- m.sp + 1;
        m.ip <- m.ip + 1;
        m.compare_reg <- false;
        execute m
    | Some AssertWordBoundary ->
        (* Restore sp to original position *)
        if m.forward then m.sp <- m.sp + 1 else m.sp <- m.sp - 1;
        if not (Bool.equal m.compare_reg m.word_boundary_reg) then (
          m.ip <- m.ip + 1;
          m.compare_reg <- false;
          execute m)
        else (
          m.compare_reg <- false;
          if backtrack m then execute m else false)
    | Some AssertNotWordBoundary ->
        (* Restore sp to original position *)
        if m.forward then m.sp <- m.sp + 1 else m.sp <- m.sp - 1;
        if Bool.equal m.compare_reg m.word_boundary_reg then (
          m.ip <- m.ip + 1;
          m.compare_reg <- false;
          execute m)
        else (
          m.compare_reg <- false;
          if backtrack m then execute m else false)
    | Some BackReference ->
        let ic = decode_u8_a w in
        let group_idx = m.code.(m.ip + 1) in
        let start_pt = m.capture_points.(group_idx * 2) in
        let end_pt = m.capture_points.((group_idx * 2) + 1) in
        if start_pt = empty_index || end_pt = empty_index then (
          (* Empty capture — always matches *)
          m.ip <- m.ip + 2;
          execute m)
        else
          let captured_len = end_pt - start_pt in
          let matches_ok =
            if ic = 1 then
              (* Case insensitive backreference *)
              execute_backreference_ci m start_pt captured_len
            else execute_backreference_exact m start_pt captured_len
          in
          if matches_ok then (
            m.ip <- m.ip + 2;
            execute m)
          else if backtrack m then execute m
          else false
    | Some ConsumeIfTrue ->
        if m.compare_reg && has_current m then (
          advance_cp m;
          m.ip <- m.ip + 1;
          m.compare_reg <- false;
          execute m)
        else (
          m.compare_reg <- false;
          if backtrack m then execute m else false)
    | Some ConsumeIfFalse ->
        if (not m.compare_reg) && has_current m then (
          advance_cp m;
          m.ip <- m.ip + 1;
          m.compare_reg <- false;
          execute m)
        else (
          m.compare_reg <- false;
          if backtrack m then execute m else false)
    | Some CompareEquals ->
        let cp = decode_u24 w in
        if has_current m && current_cp m = cp then m.compare_reg <- true;
        m.ip <- m.ip + 1;
        execute m
    | Some CompareBetween ->
        let start_cp = decode_u24 w in
        let end_cp = m.code.(m.ip + 1) in
        (if has_current m then
           let cur = current_cp m in
           if cur >= start_cp && cur < end_cp then m.compare_reg <- true);
        m.ip <- m.ip + 2;
        execute m
    | Some UnicodePropertyTest ->
        let test_idx = decode_u24 w in
        (if has_current m && test_idx < Array.length m.property_tests then
           let cp = current_cp m in
           if cp >= 0 then
             let u = Stdlib.Uchar.of_int cp in
             if m.property_tests.(test_idx) u then m.compare_reg <- true);
        m.ip <- m.ip + 1;
        execute m
    | Some Lookaround ->
        let la_is_ahead = decode_u8_a w = 1 in
        let la_is_positive = decode_u8_b w = 1 in
        let body_target = m.code.(m.ip + 1) in
        (* Save state *)
        let saved_sp = m.sp in
        let saved_forward = m.forward in
        m.ip <- m.ip + 2;
        let next_ip = m.ip in
        (* Save backtrack stack state *)
        let old_bt_len = m.bt.len in
        let old_bt_base = m.bt_base in
        m.bt_base <- m.bt.len;
        m.forward <- la_is_ahead;
        m.ip <- body_target;
        let is_match = execute m in
        if is_match then bt_push m.bt (RestoreBacktrackStack old_bt_len)
        else
          assert (
            (* Backtrack stack should have been restored *)
            m.bt.len = old_bt_len);
        m.bt_base <- old_bt_base;
        if Bool.equal is_match la_is_positive then (
          m.sp <- saved_sp;
          m.forward <- saved_forward;
          m.ip <- next_ip;
          execute m)
        else (
          m.forward <- saved_forward;
          if backtrack m then execute m else false)
    | None ->
        (* Unknown opcode *)
        false

and execute_backreference_exact m start_pt len =
  if m.forward then (
    if m.sp + len > m.input_len then false
    else
      let ok = ref true in
      for i = 0 to len - 1 do
        if m.input.(start_pt + i) <> m.input.(m.sp + i) then ok := false
      done;
      if !ok then (
        m.sp <- m.sp + len;
        true)
      else false)
  else if m.sp - len < 0 then false
  else
    let ok = ref true in
    for i = 0 to len - 1 do
      if m.input.(start_pt + i) <> m.input.(m.sp - len + i) then ok := false
    done;
    if !ok then (
      m.sp <- m.sp - len;
      true)
    else false

and execute_backreference_ci m start_pt len =
  if m.forward then (
    if m.sp + len > m.input_len then false
    else
      let ok = ref true in
      for i = 0 to len - 1 do
        let a = m.input.(start_pt + i) in
        let b = m.input.(m.sp + i) in
        if a <> b then
          (* Simple ASCII case fold *)
          let la = Char.lowercase (Char.unsafe_of_int a) in
          let lb = Char.lowercase (Char.unsafe_of_int b) in
          if not (Char.equal la lb) then ok := false
      done;
      if !ok then (
        m.sp <- m.sp + len;
        true)
      else false)
  else if m.sp - len < 0 then false
  else
    let ok = ref true in
    for i = 0 to len - 1 do
      let a = m.input.(start_pt + i) in
      let b = m.input.(m.sp - len + i) in
      if a <> b then
        let la = Char.lowercase (Char.unsafe_of_int a) in
        let lb = Char.lowercase (Char.unsafe_of_int b) in
        if not (Char.equal la lb) then ok := false
    done;
    if !ok then (
      m.sp <- m.sp - len;
      true)
    else false

(* ================================================================== *)
(* Build match result                                                   *)
(* ================================================================== *)

let build_match m (compiled : Compiled_regexp.t) : match_result =
  let num_groups = compiled.num_capture_groups + 1 in
  let captures = Array.create ~len:num_groups None in
  for i = 0 to num_groups - 1 do
    let start_pt = m.capture_points.(i * 2) in
    let end_pt = m.capture_points.((i * 2) + 1) in
    if start_pt <> empty_index && end_pt <> empty_index then
      captures.(i) <- Some { cap_start = start_pt; cap_end = end_pt }
  done;
  { captures }

(* ================================================================== *)
(* Public API                                                           *)
(* ================================================================== *)

(** Run the regexp matcher on the given input string, starting at the given code
    point index. Returns [Some match_result] on success, [None] on failure. *)
let run_on_codepoints (compiled : Compiled_regexp.t) ~(input_cps : int array)
    ~(start_index : int) : match_result option =
  let m = create_matcher compiled input_cps start_index in
  if execute m then Some (build_match m compiled) else None

let run_has_match_on_codepoints (compiled : Compiled_regexp.t)
    ~(input_cps : int array) ~(start_index : int) : bool =
  let capture_mode =
    if compiled.num_capture_groups = 0 then Capture_none else Capture_all
  in
  let m = create_matcher ~capture_mode compiled input_cps start_index in
  execute m

let run_match_span_on_codepoints (compiled : Compiled_regexp.t)
    ~(input_cps : int array) ~(start_index : int) : (int * int) option =
  let capture_mode =
    if compiled.num_capture_groups = 0 then Capture_full_match_only
    else Capture_all
  in
  let m = create_matcher ~capture_mode compiled input_cps start_index in
  if execute m then
    let cap_start = m.capture_points.(0) in
    let cap_end = m.capture_points.(1) in
    if cap_start <> empty_index && cap_end <> empty_index then
      Some (cap_start, cap_end)
    else Some (m.sp, m.sp)
  else None

let run (compiled : Compiled_regexp.t) ~(input : string) ~(start_index : int) :
    match_result option =
  let input_cps = string_to_codepoints input in
  run_on_codepoints compiled ~input_cps ~start_index

let run_has_match (compiled : Compiled_regexp.t) ~(input : string)
    ~(start_index : int) : bool =
  let input_cps = string_to_codepoints input in
  run_has_match_on_codepoints compiled ~input_cps ~start_index

let run_match_span (compiled : Compiled_regexp.t) ~(input : string)
    ~(start_index : int) : (int * int) option =
  let input_cps = string_to_codepoints input in
  run_match_span_on_codepoints compiled ~input_cps ~start_index

(** Convenience: compile a pattern + flags and run against input. *)
let exec ~pattern ~flags ~input ~start_index : match_result option =
  let regexp = Regexp_parser.parse ~pattern ~flags_str:flags in
  let compiled =
    Regexp_compiler.compile regexp ~escaped_pattern_source:pattern
  in
  run compiled ~input ~start_index
