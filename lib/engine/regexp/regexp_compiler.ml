(** RegExp AST → bytecode compiler — port of brimstone's compiler.rs.

    Uses block-based IR: the compiler emits instructions into basic blocks (Vec
    of Vec of u32). Branch/jump targets reference block IDs. After compilation,
    blocks are flattened into a linear instruction array and block ID references
    are patched to byte offsets.

    Key features:
    - Preamble for non-sticky patterns (equivalent to .*? prefix)
    - Quantifier compilation (greedy/lazy, bounded/unbounded, progress guards)
    - Character class comparison accumulator pattern
    - Capture group save/restore on backtrack stack
    - Lookaround (creates sub-execution frame)
    - Word boundary two-phase check *)

open Base
open Regexp_ast
open Regexp_instruction

type block_id = int

type t = {
  mutable blocks : int array list;
      (** List of basic blocks, each an array of instruction words *)
  mutable flags : flags;
  mutable current_block_id : block_id;
  mutable num_progress_points : int;
  mutable num_loop_registers : int;
  mutable is_forward : bool;
  mutable repetition_depth : int;
  mutable property_tests : (Uchar.t -> bool) list;
      (** Accumulated Unicode property test functions for \p{} escapes *)
}
(** Compiler state *)

type sub_expr_info = { always_consumes : bool; captures : int list }
(** Info about a compiled subexpression, needed by parent compilation. *)

let no_captures always_consumes = { always_consumes; captures = [] }
let max_inlined_repetitions = 10

(* ================================================================== *)
(* Block management                                                     *)
(* ================================================================== *)

let new_block (c : t) : block_id =
  let id = List.length c.blocks in
  c.blocks <- c.blocks @ [ [||] ];
  id

let get_block c id = List.nth_exn c.blocks id

let set_block c id arr =
  c.blocks <- List.mapi c.blocks ~f:(fun i b -> if i = id then arr else b)

let current_buf c = get_block c c.current_block_id

let append_words c words =
  let cur = current_buf c in
  set_block c c.current_block_id (Array.append cur words)

let set_current_block c id = c.current_block_id <- id

(* ================================================================== *)
(* Emit helpers                                                         *)
(* ================================================================== *)

let emit1 c w = append_words c [| w |]
let emit2 c w1 w2 = append_words c [| w1; w2 |]
let emit3 c w1 w2 w3 = append_words c [| w1; w2; w3 |]
let emit4 c w1 w2 w3 w4 = append_words c [| w1; w2; w3; w4 |]
let emit_literal c cp = emit1 c (pack_op_u24 Literal cp)
let emit_wildcard c = emit1 c (pack_op Wildcard)
let emit_wildcard_no_newline c = emit1 c (pack_op WildcardNoNewline)
let emit_jump c target = emit2 c (pack_op Jump) target
let emit_branch c first second = emit3 c (pack_op Branch) first second
let emit_accept c = emit1 c (pack_op Accept)
let emit_fail c = emit1 c (pack_op Fail)
let emit_mark_capture c idx = emit2 c (pack_op MarkCapturePoint) idx
let emit_clear_capture c group_idx = emit2 c (pack_op ClearCapture) group_idx
let emit_progress c idx = emit2 c (pack_op Progress) idx

let emit_loop c reg max_val end_target =
  emit4 c (pack_op Loop) reg max_val end_target

let emit_assert_start c = emit1 c (pack_op AssertStart)
let emit_assert_end c = emit1 c (pack_op AssertEnd)
let emit_assert_start_or_newline c = emit1 c (pack_op AssertStartOrNewline)
let emit_assert_end_or_newline c = emit1 c (pack_op AssertEndOrNewline)
let emit_word_boundary_prev c = emit1 c (pack_op WordBoundaryPrev)
let emit_assert_word_boundary c = emit1 c (pack_op AssertWordBoundary)
let emit_assert_not_word_boundary c = emit1 c (pack_op AssertNotWordBoundary)

let emit_backreference c ic group_idx =
  emit2 c (pack_op_u8_u8 BackReference (if ic then 1 else 0) 0) group_idx

let emit_consume_if_true c = emit1 c (pack_op ConsumeIfTrue)
let emit_consume_if_false c = emit1 c (pack_op ConsumeIfFalse)
let emit_compare_equals c cp = emit1 c (pack_op_u24 CompareEquals cp)

let emit_compare_between c start_cp end_cp =
  emit2 c (pack_op_u24 CompareBetween start_cp) end_cp

let emit_lookaround_instr c is_ahead is_positive body_target =
  emit2 c
    (pack_op_u8_u8 Lookaround
       (if is_ahead then 1 else 0)
       (if is_positive then 1 else 0))
    body_target

let new_progress_point c =
  let idx = c.num_progress_points in
  c.num_progress_points <- c.num_progress_points + 1;
  idx

let new_loop_register c =
  let idx = c.num_loop_registers in
  c.num_loop_registers <- c.num_loop_registers + 1;
  idx

(* ================================================================== *)
(* Character class sets (simplified — no ICU code point inversion list) *)
(* ================================================================== *)

type code_point_set = (int * int) list
(** Ranges represented as sorted list of (start_inclusive, end_exclusive) pairs *)

(** Predefined sets *)
let word_set : code_point_set =
  [
    (Char.to_int '0', Char.to_int '9' + 1);
    (Char.to_int 'A', Char.to_int 'Z' + 1);
    (Char.to_int '_', Char.to_int '_' + 1);
    (Char.to_int 'a', Char.to_int 'z' + 1);
  ]

let digit_set : code_point_set = [ (Char.to_int '0', Char.to_int '9' + 1) ]

let whitespace_set : code_point_set =
  [
    (0x0009, 0x000E);
    (* \t through \r *)
    (0x0020, 0x0021);
    (* space *)
    (0x00A0, 0x00A1);
    (* non-breaking space *)
    (0x1680, 0x1681);
    (0x2000, 0x200B);
    (* en space through hair space *)
    (0x2028, 0x202A);
    (* line/paragraph separator *)
    (0x202F, 0x2030);
    (0x205F, 0x2060);
    (0x3000, 0x3001);
    (0xFEFF, 0xFF00);
  ]

let complement_set (set : code_point_set) : code_point_set =
  (* Build complement in [0, 0x10FFFF] *)
  let result = ref [] in
  let prev = ref 0 in
  List.iter set ~f:(fun (s, e) ->
      if !prev < s then result := (!prev, s) :: !result;
      prev := e);
  if !prev <= 0x10FFFF then result := (!prev, 0x110000) :: !result;
  List.rev !result

let predefined_to_set = function
  | Digit -> digit_set
  | NotDigit -> complement_set digit_set
  | Word -> word_set
  | NotWord -> complement_set word_set
  | Space -> whitespace_set
  | NotSpace -> complement_set whitespace_set

(** Convert a character class to a code point set (static ranges only). Unicode
    property ranges are filtered out and handled separately. *)
let class_ranges_to_set (ranges : class_range list) : code_point_set =
  let all_ranges = ref [] in
  List.iter ranges ~f:(fun r ->
      match r with
      | Single cp -> all_ranges := (cp, cp + 1) :: !all_ranges
      | Range (s, e) -> all_ranges := (s, e + 1) :: !all_ranges
      | Predefined p ->
          all_ranges := List.rev_append (predefined_to_set p) !all_ranges
      | NestedClass _ | UnicodeProperty _ | NotUnicodeProperty _ ->
          (* Handled separately *)
          ());
  (* Sort and merge overlapping ranges *)
  let sorted =
    List.sort !all_ranges ~compare:(fun (a, _) (b, _) -> Int.compare a b)
  in
  let rec merge acc = function
    | [] -> List.rev acc
    | [ r ] -> List.rev (r :: acc)
    | (s1, e1) :: (s2, e2) :: rest ->
        if e1 >= s2 then merge acc ((s1, Int.max e1 e2) :: rest)
        else merge ((s1, e1) :: acc) ((s2, e2) :: rest)
  in
  merge [] sorted

(** Check if a class_range list contains any Unicode property elements. *)
let has_unicode_properties (ranges : class_range list) : bool =
  List.exists ranges ~f:(fun r ->
      match r with
      | UnicodeProperty _ | NotUnicodeProperty _ -> true
      | _ -> false)

(* ================================================================== *)
(* Emit character class                                                 *)
(* ================================================================== *)

let emit_set_comparisons c (set : code_point_set) =
  List.iter set ~f:(fun (start_cp, end_cp) ->
      if end_cp - start_cp = 1 then emit_compare_equals c start_cp
      else emit_compare_between c start_cp end_cp)

let emit_code_point_set c (set : code_point_set) ~is_inverted =
  (* Single code point optimization *)
  match set with
  | [ (start_cp, end_cp) ] when end_cp - start_cp = 1 && not is_inverted ->
      emit_literal c start_cp
  | _ ->
      emit_set_comparisons c set;
      if is_inverted then emit_consume_if_false c else emit_consume_if_true c

let emit_word_comparison c = emit_set_comparisons c word_set

(** Register a Unicode property test and return its index. *)
let register_property_test c (test_fn : Uchar.t -> bool) : int =
  let idx = List.length c.property_tests in
  c.property_tests <- c.property_tests @ [ test_fn ];
  idx

(** Emit a Unicode property test instruction. Sets compare register if the
    current code point passes the test at the given index. *)
let emit_unicode_property_test c idx =
  emit1 c (pack_op_u24 UnicodePropertyTest idx)

(* ================================================================== *)
(* Main compilation functions                                           *)
(* ================================================================== *)

(** Emit the preamble for non-sticky patterns: equivalent to .*? prefix *)
let emit_preamble c =
  let wildcard_block = new_block c in
  let join_block = new_block c in
  emit_branch c join_block wildcard_block;
  set_current_block c wildcard_block;
  emit_wildcard c;
  emit_branch c join_block wildcard_block;
  set_current_block c join_block

(** Emit a quantifier branch (greedy vs lazy ordering) *)
let emit_quantifier_branch c ~greedy term_block join_block =
  if greedy then emit_branch c term_block join_block
  else emit_branch c join_block term_block

(** In-block helper: execute f in a different block, then restore *)
let in_block c block_id f =
  let saved = c.current_block_id in
  set_current_block c block_id;
  let result = f () in
  set_current_block c saved;
  result

(** Compile a disjunction (alternation) *)
let rec emit_disjunction c (node : node) : sub_expr_info =
  match node with
  | Alternative alts -> emit_alternatives c alts
  | _ -> emit_node c node

and emit_alternatives c (alts : node list) : sub_expr_info =
  match alts with
  | [ single ] -> emit_node c single
  | _ ->
      let n = List.length alts in
      (* Branch blocks for the chain *)
      let branch_block_ids = Array.create ~len:(n - 1) 0 in
      branch_block_ids.(0) <- c.current_block_id;
      for i = 1 to n - 2 do
        branch_block_ids.(i) <- new_block c
      done;
      let join_block = new_block c in
      let mut_always_consumes = ref true in
      let mut_captures = ref [] in
      (* Emit each alternative *)
      let alt_blocks =
        List.mapi alts ~f:(fun _i alt ->
            let alt_block = new_block c in
            set_current_block c alt_block;
            let info = emit_node c alt in
            let exit_block = c.current_block_id in
            mut_always_consumes := !mut_always_consumes && info.always_consumes;
            mut_captures := !mut_captures @ info.captures;
            (alt_block, exit_block))
      in
      (* Link each alternative's exit to the join block *)
      List.iter alt_blocks ~f:(fun (_entry, exit_blk) ->
          set_current_block c exit_blk;
          emit_jump c join_block);
      (* Emit branch chain *)
      let alt_entries = List.map alt_blocks ~f:fst in
      let entries_arr = Array.of_list alt_entries in
      for i = 0 to n - 3 do
        set_current_block c branch_block_ids.(i);
        emit_branch c entries_arr.(i) branch_block_ids.(i + 1)
      done;
      (* Last branch: between last two alternatives *)
      set_current_block c branch_block_ids.(n - 2);
      emit_branch c entries_arr.(n - 2) entries_arr.(n - 1);
      set_current_block c join_block;
      { always_consumes = !mut_always_consumes; captures = !mut_captures }

(** Compile a single node *)
and emit_node c (node : node) : sub_expr_info =
  match node with
  | Literal cps ->
      let emit_cp cp =
        if c.flags.ignore_case && cp >= Char.to_int 'A' && cp <= Char.to_int 'z'
        then
          (* Case insensitive: emit comparison for both cases *)
          let lower = Char.to_int (Char.lowercase (Char.unsafe_of_int cp)) in
          let upper = Char.to_int (Char.uppercase (Char.unsafe_of_int cp)) in
          if lower <> upper then (
            emit_compare_equals c lower;
            emit_compare_equals c upper;
            emit_consume_if_true c)
          else emit_literal c cp
        else emit_literal c cp
      in
      if c.is_forward then List.iter cps ~f:emit_cp
      else List.iter (List.rev cps) ~f:emit_cp;
      no_captures true
  | Wildcard ->
      if c.flags.dot_all then emit_wildcard c else emit_wildcard_no_newline c;
      no_captures true
  | Sequence nodes ->
      let nodes_ordered = if c.is_forward then nodes else List.rev nodes in
      let mut_always = ref false in
      let mut_captures = ref [] in
      List.iter nodes_ordered ~f:(fun n ->
          let info = emit_node c n in
          if info.always_consumes then mut_always := true;
          mut_captures := !mut_captures @ info.captures);
      { always_consumes = !mut_always; captures = !mut_captures }
  | Alternative _ -> emit_disjunction c node
  | CharClass cc ->
      emit_char_class c cc;
      no_captures true
  | Quantifier q -> emit_quantifier c q
  | Group g -> emit_group c g
  | Assertion a ->
      emit_assertion c a;
      no_captures false
  | Backreference idx ->
      emit_backreference c c.flags.ignore_case idx;
      no_captures false
  | NamedBackreference _name ->
      (* For now, named backreferences not fully wired — treat as no-op *)
      no_captures false
  | Lookaround la -> emit_lookaround c la

(** Emit character class *)
and emit_char_class c (cc : char_class) =
  if has_unicode_properties cc.cc_ranges then
    emit_char_class_with_properties c cc
  else
    let set = class_ranges_to_set cc.cc_ranges in
    emit_code_point_set c set ~is_inverted:cc.cc_inverted

(** Emit a character class that contains Unicode property tests. Emits both
    static range comparisons and property tests into the compare accumulator,
    then consumes based on the combined result. *)
and emit_char_class_with_properties c (cc : char_class) =
  (* Emit static ranges into compare register *)
  let static_set = class_ranges_to_set cc.cc_ranges in
  emit_set_comparisons c static_set;
  (* Emit Unicode property tests into compare register *)
  List.iter cc.cc_ranges ~f:(fun r ->
      match r with
      | UnicodeProperty test_fn ->
          let idx = register_property_test c test_fn in
          emit_unicode_property_test c idx
      | NotUnicodeProperty test_fn ->
          (* For \P{X} inside a class union like [\P{Letter}], we register
             the positive test and negate at the class level via inversion.
             However, in practice \P{X} as a standalone produces an inverted
             class. For union elements, we need a negated property test. *)
          let neg_fn u = not (test_fn u) in
          let idx = register_property_test c neg_fn in
          emit_unicode_property_test c idx
      | _ -> ());
  if cc.cc_inverted then emit_consume_if_false c else emit_consume_if_true c

(** Emit quantifier *)
and emit_quantifier c (q : quantifier) : sub_expr_info =
  let is_repetition = match q.q_max with None -> true | Some max -> max > 1 in
  if is_repetition then c.repetition_depth <- c.repetition_depth + 1;
  (* Patch block: allows inserting instructions before the quantifier *)
  let _patch_block = new_block c in
  let quant_start_block = new_block c in
  emit_jump c _patch_block;
  set_current_block c quant_start_block;
  let quant_info = ref (no_captures false) in
  (* Emit mandatory repetitions *)
  if q.q_min > 0 && q.q_min <= max_inlined_repetitions then
    for _ = 1 to q.q_min do
      quant_info := emit_node c q.q_body
    done
  else if q.q_min > 0 then (
    (* Use loop instruction *)
    let loop_block = new_block c in
    let loop_end_block = new_block c in
    emit_jump c loop_block;
    in_block c loop_block (fun () ->
        let loop_reg = new_loop_register c in
        emit_loop c loop_reg q.q_min loop_end_block;
        quant_info := emit_node c q.q_body;
        emit_jump c loop_block);
    set_current_block c loop_end_block);
  (* Emit optional repetitions *)
  (match q.q_max with
  | Some max ->
      let remaining = max - q.q_min in
      if remaining = 0 then () (* Exact count — nothing extra *)
      else if remaining <= max_inlined_repetitions then (
        let join_block = new_block c in
        let mut_progress_idx = ref (-1) in
        for i = 0 to remaining - 1 do
          let pred_block = c.current_block_id in
          let term_block = new_block c in
          set_current_block c term_block;
          let info = emit_node c q.q_body in
          (* Progress guard for non-consuming terms *)
          if not info.always_consumes then (
            if !mut_progress_idx < 0 then
              mut_progress_idx := new_progress_point c;
            emit_progress c !mut_progress_idx);
          set_current_block c pred_block;
          if
            i = 0 && c.repetition_depth > 1 && not (List.is_empty info.captures)
          then emit_quantifier_branch c ~greedy:q.q_greedy term_block join_block
          else emit_quantifier_branch c ~greedy:q.q_greedy term_block join_block;
          set_current_block c term_block;
          quant_info := { !quant_info with captures = info.captures }
        done;
        emit_jump c join_block;
        set_current_block c join_block)
      else
        (* Use loop for many optional repetitions *)
        let join_block = new_block c in
        let pred_block = c.current_block_id in
        let loop_block = new_block c in
        let info =
          in_block c loop_block (fun () ->
              let loop_reg = new_loop_register c in
              emit_loop c loop_reg remaining join_block;
              let info = emit_node c q.q_body in
              (if not info.always_consumes then
                 let pi = new_progress_point c in
                 emit_progress c pi);
              emit_quantifier_branch c ~greedy:q.q_greedy loop_block join_block;
              info)
        in
        set_current_block c pred_block;
        emit_quantifier_branch c ~greedy:q.q_greedy loop_block join_block;
        quant_info := { !quant_info with captures = info.captures };
        set_current_block c join_block
  | None ->
      (* Unbounded: *? or +? or * or + *)
      let term_block = new_block c in
      let join_block = new_block c in
      let pred_block = c.current_block_id in
      set_current_block c term_block;
      let info = emit_node c q.q_body in
      quant_info := { !quant_info with captures = info.captures };
      (* From predecessor, optionally enter term block *)
      in_block c pred_block (fun () ->
          emit_quantifier_branch c ~greedy:q.q_greedy term_block join_block);
      (* Progress guard *)
      (if not info.always_consumes then
         let pi = new_progress_point c in
         emit_progress c pi);
      (* Loop back *)
      emit_quantifier_branch c ~greedy:q.q_greedy term_block join_block;
      set_current_block c join_block);
  if is_repetition then c.repetition_depth <- c.repetition_depth - 1;
  !quant_info

(** Emit capture / non-capturing group *)
and emit_group c (g : group) : sub_expr_info =
  match g.g_capture with
  | Capturing index | Named (_, index) ->
      let start_idx = index * 2 in
      let end_idx = start_idx + 1 in
      let si, ei =
        if c.is_forward then (start_idx, end_idx) else (end_idx, start_idx)
      in
      emit_mark_capture c si;
      let info = emit_disjunction c g.g_body in
      emit_mark_capture c ei;
      { info with captures = index :: info.captures }
  | NonCapturing -> emit_disjunction c g.g_body

(** Emit assertion *)
and emit_assertion c (a : assertion) =
  match a with
  | AssertStart ->
      if c.flags.multiline then emit_assert_start_or_newline c
      else emit_assert_start c
  | AssertEnd ->
      if c.flags.multiline then emit_assert_end_or_newline c
      else emit_assert_end c
  | WordBoundary ->
      emit_word_comparison c;
      emit_word_boundary_prev c;
      emit_word_comparison c;
      emit_assert_word_boundary c
  | NotWordBoundary ->
      emit_word_comparison c;
      emit_word_boundary_prev c;
      emit_word_comparison c;
      emit_assert_not_word_boundary c

(** Emit lookaround *)
and emit_lookaround c (la : lookaround) : sub_expr_info =
  let body_block = new_block c in
  emit_lookaround_instr c la.la_is_ahead la.la_is_positive body_block;
  let saved_dir = c.is_forward in
  c.is_forward <- la.la_is_ahead;
  let saved_block = c.current_block_id in
  set_current_block c body_block;
  let info = emit_disjunction c la.la_body in
  emit_accept c;
  c.is_forward <- saved_dir;
  set_current_block c saved_block;
  { info with always_consumes = false }

(* ================================================================== *)
(* Flatten and fix indices                                              *)
(* ================================================================== *)

let flatten_and_fix c =
  (* Calculate block offsets *)
  let num_blocks = List.length c.blocks in
  let id_map = Array.create ~len:num_blocks 0 in
  let offset = ref 0 in
  List.iteri c.blocks ~f:(fun i block ->
      id_map.(i) <- !offset;
      offset := !offset + Array.length block);
  (* Flatten *)
  let total = !offset in
  let instructions = Array.create ~len:total 0 in
  let pos = ref 0 in
  List.iter c.blocks ~f:(fun block ->
      Array.blit ~src:block ~src_pos:0 ~dst:instructions ~dst_pos:!pos
        ~len:(Array.length block);
      pos := !pos + Array.length block);
  (* Patch jump/branch targets *)
  let i = ref 0 in
  while !i < total do
    let w = instructions.(!i) in
    let op = decode_opcode w in
    (match op with
    | Some Jump -> instructions.(!i + 1) <- id_map.(instructions.(!i + 1))
    | Some Branch ->
        instructions.(!i + 1) <- id_map.(instructions.(!i + 1));
        instructions.(!i + 2) <- id_map.(instructions.(!i + 2))
    | Some Lookaround -> instructions.(!i + 1) <- id_map.(instructions.(!i + 1))
    | Some Loop -> instructions.(!i + 3) <- id_map.(instructions.(!i + 3))
    | _ -> ());
    (* Advance by instruction size *)
    match op with
    | Some op -> i := !i + instruction_size op
    | None -> i := !i + 1
  done;
  instructions

(* ================================================================== *)
(* Public API                                                           *)
(* ================================================================== *)

(** Compile a parsed regexp AST into bytecode. Returns a {!Compiled_regexp.t}. *)
let compile (regexp : Regexp_ast.regexp) ~escaped_pattern_source :
    Compiled_regexp.t =
  let c =
    {
      blocks = [];
      flags = regexp.re_flags;
      current_block_id = 0;
      num_progress_points = 0;
      num_loop_registers = 0;
      is_forward = true;
      repetition_depth = 0;
      property_tests = [];
    }
  in
  (* Prime with initial block *)
  let (_ : block_id) = new_block c in
  (* Preamble for non-sticky *)
  if not regexp.re_flags.sticky then emit_preamble c;
  (* Wrap in 0th capture group *)
  emit_mark_capture c 0;
  emit_disjunction c regexp.re_node |> (ignore : sub_expr_info -> unit);
  emit_mark_capture c 1;
  emit_accept c;
  let instructions = flatten_and_fix c in
  (* Build capture group names array *)
  let has_named = List.exists regexp.re_group_names ~f:(fun _ -> true) in
  let names = Array.create ~len:regexp.re_capture_count None in
  List.iter regexp.re_group_names ~f:(fun (name, idx) ->
      if idx >= 1 && idx <= regexp.re_capture_count then
        names.(idx - 1) <- Some name);
  let property_tests = Array.of_list c.property_tests in
  Compiled_regexp.create ~instructions ~escaped_pattern_source
    ~flags:regexp.re_flags ~num_capture_groups:regexp.re_capture_count
    ~num_progress_points:c.num_progress_points
    ~num_loop_registers:c.num_loop_registers ~has_named_capture_groups:has_named
    ~has_duplicate_named_capture_groups:false ~capture_group_names:names
    ~property_tests ()
