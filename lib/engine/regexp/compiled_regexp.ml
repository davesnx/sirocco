(** Compiled RegExp object — holds bytecode, capture info, flags, group names.

    Port of brimstone's compiled_regexp.rs. *)

type t = {
  instructions : int array;  (** Bytecode instruction words *)
  escaped_pattern_source : string;
      (** Pattern source, escaped for re-parsing *)
  flags : Regexp_ast.flags;  (** RegExp flags *)
  num_capture_groups : int;
      (** Number of capture groups (not counting the implicit 0th) *)
  num_progress_points : int;  (** Number of epsilon-loop progress guards *)
  num_loop_registers : int;  (** Number of bounded loop registers *)
  has_named_capture_groups : bool;
      (** Whether any named capture groups exist *)
  has_duplicate_named_capture_groups : bool;
      (** Whether any duplicate named groups exist *)
  capture_group_names : string option array;
      (** Capture group names, indexed by group index (1-based content, 0-based
          array). None = unnamed group. *)
  property_tests : (Uchar.t -> bool) array;
      (** Unicode property test functions for \p{} escapes, indexed by
          the test_index encoded in UnicodePropertyTest instructions. *)
}

let create ~instructions ~escaped_pattern_source ~flags ~num_capture_groups
    ~num_progress_points ~num_loop_registers ~has_named_capture_groups
    ~has_duplicate_named_capture_groups ~capture_group_names
    ?(property_tests = [||]) () =
  {
    instructions;
    escaped_pattern_source;
    flags;
    num_capture_groups;
    num_progress_points;
    num_loop_registers;
    has_named_capture_groups;
    has_duplicate_named_capture_groups;
    capture_group_names;
    property_tests;
  }

let disassemble t = Regexp_instruction.disassemble t.instructions
