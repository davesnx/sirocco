(** RegExp recursive-descent parser — port of brimstone's regexp_parser.rs.

    Parses a JS regexp pattern string and flags into {!Regexp_ast.regexp}.
    Supports: literals, character classes, quantifiers (greedy/lazy),
    capturing/named/non-capturing groups, assertions, backreferences,
    lookaround. Unicode-aware (u flag) mode supported. Annex B and v-flag set
    operations are deferred to a later phase. *)

open Base
open Regexp_ast

type parse_err = { position : int; message : string }
(** Parser error type *)

exception Parse_error of parse_err

type t = {
  source : string;
  mutable pos : int;
  mutable flags : Regexp_ast.flags;
  mutable num_capture_groups : int;
  mutable capture_group_names : string option list;
      (** In order, one entry per capture group *)
  mutable capture_group_name_map : (string * int) list;
      (** name -> last index *)
  mutable has_duplicate_named_capture_groups : bool;
  mutable named_backreferences : (string * int) list;
      (** (name, source_pos) pairs to resolve after parsing *)
  mutable indexed_backreferences : (int * int) list;
      (** (index, source_pos) pairs to check after parsing *)
  mutable group_depth : int;
}
(** Parser state *)

(* ================================================================== *)
(* Helpers                                                              *)
(* ================================================================== *)

let error t msg = raise (Parse_error { position = t.pos; message = msg })
let is_end t = t.pos >= String.length t.source
let current t = if is_end t then -1 else Char.to_int (String.get t.source t.pos)

let peek t =
  let next = t.pos + 1 in
  if next >= String.length t.source then -1
  else Char.to_int (String.get t.source next)

let peek2 t =
  let next = t.pos + 2 in
  if next >= String.length t.source then -1
  else Char.to_int (String.get t.source next)

let advance t = t.pos <- t.pos + 1
let advance_n t n = t.pos <- t.pos + n

let eat t ch =
  if current t = Char.to_int ch then (
    advance t;
    true)
  else false

let expect t ch =
  if current t <> Char.to_int ch then
    error t
      (Printf.sprintf "Expected '%c' but got '%c'" ch
         (if is_end t then '\x00' else String.get t.source t.pos))
  else advance t

let is_unicode_aware t = t.flags.unicode || t.flags.unicode_sets

(** Parse a Unicode property name inside \p[{...}] or \P[{...}]. Called after
    consuming 'p' or 'P' and
    '[{'. Returns the property test function. Format: \p{PropertyName}] or
    \p[{PropertyName=PropertyValue}] *)
let parse_unicode_property t : Uchar.t -> bool =
  let buf = Buffer.create 32 in
  while (not (is_end t)) && current t <> Char.to_int '}' do
    Buffer.add_char buf (Char.unsafe_of_int (current t));
    advance t
  done;
  if is_end t then error t "Unterminated Unicode property escape";
  expect t '}';
  let prop_str = Buffer.contents buf in
  if String.is_empty prop_str then error t "Empty Unicode property name";
  (* Check for PropertyName=PropertyValue format *)
  match String.lsplit2 prop_str ~on:'=' with
  | Some (name, value) -> (
      match
        Engine_unicode.Unicode_property.resolve_property_value ~name ~value
      with
      | Some test_fn -> test_fn
      | None ->
          error t (Printf.sprintf "Invalid Unicode property: %s=%s" name value))
  | None -> (
      match Engine_unicode.Unicode_property.resolve_lone_value prop_str with
      | Some test_fn -> test_fn
      | None -> error t (Printf.sprintf "Invalid Unicode property: %s" prop_str)
      )

let is_decimal_digit c = c >= Char.to_int '0' && c <= Char.to_int '9'

let is_hex_digit c =
  (c >= Char.to_int '0' && c <= Char.to_int '9')
  || (c >= Char.to_int 'a' && c <= Char.to_int 'f')
  || (c >= Char.to_int 'A' && c <= Char.to_int 'F')

let hex_value c =
  if c >= Char.to_int '0' && c <= Char.to_int '9' then c - Char.to_int '0'
  else if c >= Char.to_int 'a' && c <= Char.to_int 'f' then
    c - Char.to_int 'a' + 10
  else if c >= Char.to_int 'A' && c <= Char.to_int 'F' then
    c - Char.to_int 'A' + 10
  else -1

let is_ascii_alpha c =
  (c >= Char.to_int 'a' && c <= Char.to_int 'z')
  || (c >= Char.to_int 'A' && c <= Char.to_int 'Z')

(* ================================================================== *)
(* Parse flags                                                          *)
(* ================================================================== *)

let parse_flags (flags_str : string) : Regexp_ast.flags =
  let f = ref Regexp_ast.empty_flags in
  String.iter flags_str ~f:(fun ch ->
      match ch with
      | 'g' ->
          if !f.global then failwith "Duplicate flag 'g'";
          f := { !f with global = true }
      | 'i' ->
          if !f.ignore_case then failwith "Duplicate flag 'i'";
          f := { !f with ignore_case = true }
      | 'm' ->
          if !f.multiline then failwith "Duplicate flag 'm'";
          f := { !f with multiline = true }
      | 's' ->
          if !f.dot_all then failwith "Duplicate flag 's'";
          f := { !f with dot_all = true }
      | 'u' ->
          if !f.unicode then failwith "Duplicate flag 'u'";
          f := { !f with unicode = true }
      | 'v' ->
          if !f.unicode_sets then failwith "Duplicate flag 'v'";
          f := { !f with unicode_sets = true }
      | 'y' ->
          if !f.sticky then failwith "Duplicate flag 'y'";
          f := { !f with sticky = true }
      | 'd' ->
          if !f.has_indices then failwith "Duplicate flag 'd'";
          f := { !f with has_indices = true }
      | _ -> failwith (Printf.sprintf "Invalid flag '%c'" ch));
  if !f.unicode && !f.unicode_sets then
    failwith "Cannot have both 'u' and 'v' flags";
  !f

(* ================================================================== *)
(* Next capture group                                                   *)
(* ================================================================== *)

let next_capture_group_index t =
  let index = t.num_capture_groups + 1 in
  t.num_capture_groups <- t.num_capture_groups + 1;
  index

(* ================================================================== *)
(* Escape sequences                                                     *)
(* ================================================================== *)

let parse_hex2 t =
  let start_pos = t.pos in
  let v = ref 0 in
  for _ = 1 to 2 do
    let c = current t in
    let hv = hex_value c in
    if hv < 0 then
      error t (Printf.sprintf "Invalid hex escape at position %d" start_pos);
    v := (!v lsl 4) lor hv;
    advance t
  done;
  !v

let parse_hex4 t =
  let start_pos = t.pos in
  let v = ref 0 in
  for _ = 1 to 4 do
    let c = current t in
    let hv = hex_value c in
    if hv < 0 then
      error t (Printf.sprintf "Invalid hex escape at position %d" start_pos);
    v := (!v lsl 4) lor hv;
    advance t
  done;
  !v

(** Parse \u[{HHHH...}] or \uHHHH escape sequences. Called after consuming '\'. *)
let parse_unicode_escape t =
  (* Consume 'u' *)
  advance t;
  if eat t '{' then (
    if (* \u{HHHH...} — unicode aware mode *)
       not (is_unicode_aware t) then
      (* In non-unicode mode, just return 'u' as identity escape *)
      Char.to_int 'u'
    else
      let v = ref 0 in
      let count = ref 0 in
      while current t <> Char.to_int '}' && not (is_end t) do
        let c = current t in
        let hv = hex_value c in
        if hv < 0 then error t "Invalid unicode escape";
        v := (!v lsl 4) lor hv;
        if !v > 0x10FFFF then error t "Unicode escape out of range";
        Int.incr count;
        advance t
      done;
      if !count = 0 then error t "Empty unicode escape";
      expect t '}';
      !v)
  else
    (* \uHHHH — 4-digit hex *)
    let code_unit = parse_hex4 t in
    (* Check for surrogate pairs in unicode mode *)
    if
      is_unicode_aware t && code_unit >= 0xD800 && code_unit <= 0xDBFF
      && current t = Char.to_int '\\'
      && peek t = Char.to_int 'u'
    then (
      (* Speculatively parse second surrogate *)
      let save_pos = t.pos in
      advance_n t 2;
      (* Don't allow \u{...} for low surrogate *)
      if current t = Char.to_int '{' then (
        t.pos <- save_pos;
        code_unit)
      else
        let next_unit = parse_hex4 t in
        if next_unit >= 0xDC00 && next_unit <= 0xDFFF then
          (* Decode surrogate pair *)
          ((code_unit - 0xD800) * 0x400) + (next_unit - 0xDC00) + 0x10000
        else (
          (* Not a valid pair, restore *)
          t.pos <- save_pos;
          code_unit))
    else code_unit

(** Parse regexp escape sequence. Called with current = '\'. *)
let parse_regexp_escape t =
  (* skip the backslash *)
  advance t;
  let c = current t in
  match Char.unsafe_of_int c with
  | 'f' ->
      advance t;
      0x000C
  | 'n' ->
      advance t;
      Char.to_int '\n'
  | 'r' ->
      advance t;
      Char.to_int '\r'
  | 't' ->
      advance t;
      Char.to_int '\t'
  | 'v' ->
      advance t;
      0x000B
  | 'c' ->
      let next = peek t in
      if is_ascii_alpha next then (
        let value = next % 32 in
        advance_n t 2;
        value)
      else if
        (* In non-unicode mode, \c without valid control char could be literal *)
        is_unicode_aware t
      then error t "Invalid control escape"
      else Char.to_int '\\'
  | 'x' ->
      advance t;
      parse_hex2 t
  | 'u' -> parse_unicode_escape t
  | '0' ->
      let next = peek t in
      if not (is_decimal_digit next) then (
        advance t;
        0)
      else if is_unicode_aware t then
        error t "Invalid escape: \\0 followed by digit"
      else (
        (* Legacy octal — simplified: just return 0 and skip *)
        advance t;
        0)
  | '/' | '\\' | '^' | '$' | '.' | '*' | '+' | '?' | '(' | ')' | '[' | ']' | '{'
  | '}' | '|' ->
      advance t;
      c
  | _ ->
      if is_unicode_aware t then
        error t (Printf.sprintf "Invalid escape '\\%c'" (Char.unsafe_of_int c))
      else (
        (* Identity escape in non-unicode mode *)
        advance t;
        c)

(* ================================================================== *)
(* Character class parsing                                              *)
(* ================================================================== *)

(** Parse a character class atom inside [...]. Returns a class_range. *)
let rec parse_class_atom t : Regexp_ast.class_range =
  let c = current t in
  if c = Char.to_int '\\' then
    let next = peek t in
    match Char.unsafe_of_int next with
    | 'w' ->
        advance_n t 2;
        Predefined Word
    | 'W' ->
        advance_n t 2;
        Predefined NotWord
    | 'd' ->
        advance_n t 2;
        Predefined Digit
    | 'D' ->
        advance_n t 2;
        Predefined NotDigit
    | 's' ->
        advance_n t 2;
        Predefined Space
    | 'S' ->
        advance_n t 2;
        Predefined NotSpace
    | 'b' ->
        advance_n t 2;
        Single 0x0008 (* backspace *)
    | '-' when is_unicode_aware t ->
        advance_n t 2;
        Single (Char.to_int '-')
    | 'p' when is_unicode_aware t ->
        advance_n t 2;
        if current t <> Char.to_int '{' then
          error t "Invalid Unicode property escape: expected '{'";
        advance t;
        let test_fn = parse_unicode_property t in
        UnicodeProperty test_fn
    | 'P' when is_unicode_aware t ->
        advance_n t 2;
        if current t <> Char.to_int '{' then
          error t "Invalid Unicode property escape: expected '{'";
        advance t;
        let test_fn = parse_unicode_property t in
        NotUnicodeProperty test_fn
    | _ ->
        let cp = parse_regexp_escape t in
        Single cp
  else (
    advance t;
    Single c)

and parse_character_class t : Regexp_ast.node =
  (* consume '[' *)
  advance t;
  let inverted = eat t '^' in
  let ranges = ref [] in
  let finished = ref false in
  while not !finished do
    if is_end t then error t "Unterminated character class";
    if eat t ']' then finished := true
    else
      let atom = parse_class_atom t in
      if eat t '-' then (
        if (* Could be a range or trailing dash *)
           current t = Char.to_int ']'
        then (
          (* Trailing dash: add atom and '-' *)
          ranges := Single (Char.to_int '-') :: atom :: !ranges;
          advance t;
          finished := true)
        else
          let end_atom = parse_class_atom t in
          let start_cp =
            match atom with
            | Single cp -> cp
            | _ -> error t "Invalid character class range start"
          in
          let end_cp =
            match end_atom with
            | Single cp -> cp
            | _ -> error t "Invalid character class range end"
          in
          if end_cp < start_cp then error t "Invalid character class range";
          ranges := Range (start_cp, end_cp) :: !ranges)
      else ranges := atom :: !ranges
  done;
  CharClass
    {
      cc_ranges = List.rev !ranges;
      cc_expression_type = ClassUnion;
      cc_inverted = inverted;
    }

(* ================================================================== *)
(* Quantifier parsing                                                   *)
(* ================================================================== *)

let parse_decimal_digits t =
  if not (is_decimal_digit (current t)) then error t "Expected decimal digit";
  let v = ref 0 in
  while is_decimal_digit (current t) do
    v := (!v * 10) + (current t - Char.to_int '0');
    advance t
  done;
  !v

let parse_quantifier t (atom : Regexp_ast.node) : Regexp_ast.node =
  let c = current t in
  let bounds =
    if c = Char.to_int '*' then (
      advance t;
      Some (0, None))
    else if c = Char.to_int '+' then (
      advance t;
      Some (1, None))
    else if c = Char.to_int '?' then (
      advance t;
      Some (0, Some 1))
    else if c = Char.to_int '{' then (
      let save_pos = t.pos in
      advance t;
      (* Try to parse {n}, {n,}, {n,m} *)
      if not (is_decimal_digit (current t)) then (
        (* Not a quantifier, restore *)
        t.pos <- save_pos;
        None)
      else
        let lower = parse_decimal_digits t in
        let upper =
          if eat t ',' then
            if current t = Char.to_int '}' then None
            else
              let u = parse_decimal_digits t in
              Some u
          else Some lower
        in
        if current t <> Char.to_int '}' then
          if
            (* Not a valid quantifier in non-unicode mode, restore *)
            is_unicode_aware t
          then error t "Invalid quantifier"
          else (
            t.pos <- save_pos;
            None)
        else (
          advance t;
          (* Validate bounds *)
          (match upper with
          | Some u when u < lower -> error t "Invalid quantifier bounds"
          | _ -> ());
          Some (lower, upper)))
    else None
  in
  match bounds with
  | None -> atom
  | Some (q_min, q_max) ->
      (* Check for lazy modifier *)
      let q_greedy = not (eat t '?') in
      (* Check if atom is a non-quantifiable assertion *)
      (match atom with
      | Assertion _ -> error t "Cannot quantify an assertion"
      | _ -> ());
      Quantifier { q_body = atom; q_min; q_max; q_greedy }

(* ================================================================== *)
(* Group parsing                                                        *)
(* ================================================================== *)

let rec parse_group t : Regexp_ast.node =
  (* consume '(' *)
  advance t;
  t.group_depth <- t.group_depth + 1;
  let result =
    if eat t '?' then
      let c = current t in
      if c = Char.to_int ':' then (
        (* Non-capturing group *)
        advance t;
        let body = parse_disjunction t in
        expect t ')';
        Group { g_body = body; g_capture = NonCapturing })
      else if c = Char.to_int '=' then (
        (* Positive lookahead *)
        advance t;
        let body = parse_disjunction t in
        expect t ')';
        Lookaround { la_is_ahead = true; la_is_positive = true; la_body = body })
      else if c = Char.to_int '!' then (
        (* Negative lookahead *)
        advance t;
        let body = parse_disjunction t in
        expect t ')';
        Lookaround
          { la_is_ahead = true; la_is_positive = false; la_body = body })
      else if c = Char.to_int '<' then (
        advance t;
        let c2 = current t in
        if c2 = Char.to_int '=' then (
          (* Positive lookbehind *)
          advance t;
          let body = parse_disjunction t in
          expect t ')';
          Lookaround
            { la_is_ahead = false; la_is_positive = true; la_body = body })
        else if c2 = Char.to_int '!' then (
          (* Negative lookbehind *)
          advance t;
          let body = parse_disjunction t in
          expect t ')';
          Lookaround
            { la_is_ahead = false; la_is_positive = false; la_body = body })
        else
          (* Named capture group (?<name>...) *)
          let name = parse_group_name t in
          expect t '>';
          let index = next_capture_group_index t in
          t.capture_group_names <- t.capture_group_names @ [ Some name ];
          (* Check for duplicate name *)
          let prev =
            List.Assoc.find t.capture_group_name_map ~equal:String.equal name
          in
          (match prev with
          | Some _ -> t.has_duplicate_named_capture_groups <- true
          | None -> ());
          t.capture_group_name_map <-
            List.Assoc.add t.capture_group_name_map ~equal:String.equal name
              index;
          let body = parse_disjunction t in
          expect t ')';
          Group { g_body = body; g_capture = Named (name, index) })
      else error t "Invalid group specifier"
    else
      (* Numbered capturing group *)
      let index = next_capture_group_index t in
      t.capture_group_names <- t.capture_group_names @ [ None ];
      let body = parse_disjunction t in
      expect t ')';
      Group { g_body = body; g_capture = Capturing index }
  in
  t.group_depth <- t.group_depth - 1;
  result

and parse_group_name t : string =
  let buf = Buffer.create 16 in
  while
    (not (is_end t))
    && current t <> Char.to_int '>'
    && current t <> Char.to_int ')'
  do
    Buffer.add_char buf (Char.unsafe_of_int (current t));
    advance t
  done;
  if Buffer.length buf = 0 then error t "Empty group name";
  Buffer.contents buf

(* ================================================================== *)
(* Disjunction / Alternative / Term                                     *)
(* ================================================================== *)

and parse_disjunction t : Regexp_ast.node =
  let alternatives = ref [ parse_alternative t ] in
  while eat t '|' do
    if is_end t then
      (* trailing | means empty alternative *)
      alternatives := Sequence [] :: !alternatives
    else alternatives := parse_alternative t :: !alternatives
  done;
  let alts = List.rev !alternatives in
  match alts with [ single ] -> single | _ -> Alternative alts

and parse_alternative t : Regexp_ast.node =
  let terms = ref [] in
  let rec loop () =
    if is_end t then ()
    else
      let c = current t in
      (* Check for alternative/group terminators *)
      if c = Char.to_int '|' then ()
      else if c = Char.to_int ')' then
        if t.group_depth > 0 then () else error t "Unexpected ')'"
      else
        let term = parse_term t in
        terms := term :: !terms;
        loop ()
  in
  loop ();
  let term_list = List.rev !terms in
  (* Merge adjacent literals *)
  let merged = merge_literals term_list in
  match merged with [ single ] -> single | _ -> Sequence merged

and merge_literals (nodes : Regexp_ast.node list) : Regexp_ast.node list =
  let rec aux acc = function
    | [] -> List.rev acc
    | Literal cps1 :: Literal cps2 :: rest ->
        aux acc (Literal (cps1 @ cps2) :: rest)
    | node :: rest -> aux (node :: acc) rest
  in
  aux [] nodes

and parse_term t : Regexp_ast.node =
  let atom = parse_atom t in
  parse_quantifier t atom

and parse_atom t : Regexp_ast.node =
  let c = current t in
  match Char.unsafe_of_int c with
  | '.' ->
      advance t;
      Wildcard
  | '(' -> parse_group t
  | '[' -> parse_character_class t
  | '^' ->
      advance t;
      Assertion AssertStart
  | '$' ->
      advance t;
      Assertion AssertEnd
  | '\\' -> parse_escape_atom t
  | '*' | '+' | '?' -> error t "Unexpected quantifier"
  | '{' ->
      if is_unicode_aware t then (
        (* Check if it looks like a quantifier *)
        let save = t.pos in
        advance t;
        if is_decimal_digit (current t) then (
          t.pos <- save;
          error t "Unexpected quantifier")
        else (
          t.pos <- save;
          advance t;
          Literal [ Char.to_int '{' ]))
      else (
        advance t;
        Literal [ Char.to_int '{' ])
  | '}' | ']' ->
      if is_unicode_aware t then error t "Unexpected character"
      else (
        advance t;
        Literal [ c ])
  | _ ->
      advance t;
      Literal [ c ]

and parse_escape_atom t : Regexp_ast.node =
  let next = peek t in
  match Char.unsafe_of_int next with
  (* Character class shorthands *)
  | 'w' ->
      advance_n t 2;
      CharClass
        {
          cc_ranges = [ Predefined Word ];
          cc_expression_type = ClassUnion;
          cc_inverted = false;
        }
  | 'W' ->
      advance_n t 2;
      CharClass
        {
          cc_ranges = [ Predefined NotWord ];
          cc_expression_type = ClassUnion;
          cc_inverted = false;
        }
  | 'd' ->
      advance_n t 2;
      CharClass
        {
          cc_ranges = [ Predefined Digit ];
          cc_expression_type = ClassUnion;
          cc_inverted = false;
        }
  | 'D' ->
      advance_n t 2;
      CharClass
        {
          cc_ranges = [ Predefined NotDigit ];
          cc_expression_type = ClassUnion;
          cc_inverted = false;
        }
  | 's' ->
      advance_n t 2;
      CharClass
        {
          cc_ranges = [ Predefined Space ];
          cc_expression_type = ClassUnion;
          cc_inverted = false;
        }
  | 'S' ->
      advance_n t 2;
      CharClass
        {
          cc_ranges = [ Predefined NotSpace ];
          cc_expression_type = ClassUnion;
          cc_inverted = false;
        }
  (* Assertions *)
  | 'b' ->
      advance_n t 2;
      Assertion WordBoundary
  | 'B' ->
      advance_n t 2;
      Assertion NotWordBoundary
  (* Backreferences \1-\9 *)
  | '1' .. '9' ->
      advance t;
      (* Skip the backslash *)
      let index = parse_decimal_digits t in
      t.indexed_backreferences <- (index, t.pos) :: t.indexed_backreferences;
      Backreference index
  (* Named backreferences \k<name> *)
  | 'k' ->
      advance_n t 2;
      expect t '<';
      let name = parse_group_name t in
      expect t '>';
      t.named_backreferences <- (name, t.pos) :: t.named_backreferences;
      NamedBackreference name
  (* Unicode property escapes \p{...} and \P{...} *)
  | 'p' ->
      if not (is_unicode_aware t) then (
        (* In non-unicode mode, \p is an identity escape *)
        advance_n t 2;
        Literal [ Char.to_int 'p' ])
      else (
        advance_n t 2;
        if current t <> Char.to_int '{' then
          error t "Invalid Unicode property escape: expected '{'";
        advance t;
        let test_fn = parse_unicode_property t in
        CharClass
          {
            cc_ranges = [ UnicodeProperty test_fn ];
            cc_expression_type = ClassUnion;
            cc_inverted = false;
          })
  | 'P' ->
      if not (is_unicode_aware t) then (
        advance_n t 2;
        Literal [ Char.to_int 'P' ])
      else (
        advance_n t 2;
        if current t <> Char.to_int '{' then
          error t "Invalid Unicode property escape: expected '{'";
        advance t;
        let test_fn = parse_unicode_property t in
        CharClass
          {
            cc_ranges = [ NotUnicodeProperty test_fn ];
            cc_expression_type = ClassUnion;
            cc_inverted = false;
          })
  (* Other escape sequences *)
  | _ ->
      let cp = parse_regexp_escape t in
      Literal [ cp ]

(* ================================================================== *)
(* Resolve backreferences                                               *)
(* ================================================================== *)

let resolve_backreferences t =
  (* Check indexed backreferences *)
  List.iter t.indexed_backreferences ~f:(fun (index, _pos) ->
      if index > t.num_capture_groups then
        error t
          (Printf.sprintf "Invalid backreference \\%d (only %d capture groups)"
             index t.num_capture_groups))

(* ================================================================== *)
(* Public API                                                           *)
(* ================================================================== *)

(** Parse a regexp pattern and flags into an AST. Raises [Parse_error] on
    invalid patterns. *)
let parse ~pattern ~flags_str : Regexp_ast.regexp =
  let flags = parse_flags flags_str in
  let t =
    {
      source = pattern;
      pos = 0;
      flags;
      num_capture_groups = 0;
      capture_group_names = [];
      capture_group_name_map = [];
      has_duplicate_named_capture_groups = false;
      named_backreferences = [];
      indexed_backreferences = [];
      group_depth = 0;
    }
  in
  let node = parse_disjunction t in
  (* Verify all input consumed *)
  if not (is_end t) then error t "Unexpected character after pattern";
  (* Resolve backreferences *)
  resolve_backreferences t;
  (* Build group names list *)
  let group_names =
    List.filter_mapi t.capture_group_names ~f:(fun i name_opt ->
        match name_opt with Some name -> Some (name, i + 1) | None -> None)
  in
  {
    re_node = node;
    re_flags = flags;
    re_capture_count = t.num_capture_groups;
    re_group_names = group_names;
  }
