(** Parse test262 YAML frontmatter from test files.

    Each test262 file has a YAML-like metadata block between [/*---] and
    [---* /] markers. We parse this into a structured [test_config] record.

    We do NOT use a full YAML library — the subset used by test262 is simple
    enough to parse directly with string operations. *)

(** Phase of an expected error for negative tests. *)
type test_phase = Parse | Resolution | Runtime

type negative = { phase : test_phase; error_type : string }
(** Expected negative result: error type + phase. *)

(** Test execution mode, derived from flags. *)
type test_mode =
  | Script  (** Run twice: once non-strict, once with "use strict" prepended. *)
  | StrictScript  (** Run once with "use strict" prepended. *)
  | NonStrictScript  (** Run once without strict mode. *)
  | Module  (** Run as ES module (always strict). *)

type test_config = {
  path : string;  (** Relative path from test262/test/ root. *)
  description : string;
  mode : test_mode;
  is_async : bool;
  is_raw : bool;
  features : string list;
  negative : negative option;
  includes : string list;  (** Harness files to prepend. *)
}
(** Parsed frontmatter for a single test262 test file. *)

(** Extract the YAML frontmatter string from a test file's contents. Returns
    [None] if no frontmatter block is found. *)
let extract_frontmatter contents =
  match String.index_opt contents '/' with
  | None -> None
  | Some _ -> (
      (* Search for /*--- marker *)
      let marker_start = "/*---" in
      let marker_end = "---*/" in
      match
        ( (let rec find_substr s pat i =
             if i + String.length pat > String.length s then None
             else if String.sub s i (String.length pat) = pat then Some i
             else find_substr s pat (i + 1)
           in
           find_substr contents marker_start 0),
          let rec find_substr s pat i =
            if i + String.length pat > String.length s then None
            else if String.sub s i (String.length pat) = pat then Some i
            else find_substr s pat (i + 1)
          in
          find_substr contents marker_end 0 )
      with
      | Some start_pos, Some end_pos ->
          let yaml_start = start_pos + String.length marker_start in
          if yaml_start < end_pos then
            Some (String.sub contents yaml_start (end_pos - yaml_start))
          else None
      | _ -> None)

(** Trim whitespace from both ends of a string. *)
let trim s =
  let len = String.length s in
  let i = ref 0 in
  while
    !i < len && (s.[!i] = ' ' || s.[!i] = '\t' || s.[!i] = '\n' || s.[!i] = '\r')
  do
    incr i
  done;
  let j = ref (len - 1) in
  while
    !j >= !i && (s.[!j] = ' ' || s.[!j] = '\t' || s.[!j] = '\n' || s.[!j] = '\r')
  do
    decr j
  done;
  if !i > !j then "" else String.sub s !i (!j - !i + 1)

(** Parse a YAML-style inline list: [item1, item2, item3] *)
let parse_inline_list s =
  let s = trim s in
  if String.length s >= 2 && s.[0] = '[' && s.[String.length s - 1] = ']' then
    let inner = String.sub s 1 (String.length s - 2) in
    if trim inner = "" then []
    else
      String.split_on_char ',' inner
      |> List.map trim
      |> List.filter (fun s -> s <> "")
  else if s = "" then []
  else [ s ]

(** Parse frontmatter YAML into a test_config.

    The YAML subset used by test262 is very limited:
    - Top-level key: value pairs
    - Inline lists: [item1, item2]
    - Nested objects (only 'negative' uses this, with indented key: value)
    - Multi-line strings with | or > (we just skip these) *)
let parse_frontmatter ~path yaml_str =
  let lines = String.split_on_char '\n' yaml_str in
  let description = ref "" in
  let flags = ref [] in
  let features = ref [] in
  let includes = ref [] in
  let neg_phase = ref None in
  let neg_type = ref None in
  let in_negative = ref false in
  let in_multiline = ref false in
  List.iter
    (fun line ->
      let trimmed = trim line in
      if trimmed = "" then (
        in_multiline := false;
        in_negative := false)
      else if !in_multiline then
        (* Skip continuation lines of multi-line strings *)
        ()
      else if !in_negative then
        if
          (* Parse indented negative sub-keys *)
          String.length line > 0 && (line.[0] = ' ' || line.[0] = '\t')
        then
          match String.index_opt trimmed ':' with
          | Some colon_pos -> (
              let key = trim (String.sub trimmed 0 colon_pos) in
              let value =
                trim
                  (String.sub trimmed (colon_pos + 1)
                     (String.length trimmed - colon_pos - 1))
              in
              match key with
              | "phase" -> neg_phase := Some value
              | "type" -> neg_type := Some value
              | _ -> ())
          | None -> ()
        else (
          (* Not indented — back to top level *)
          in_negative := false;
          (* Re-parse this line as a top-level key *)
          match String.index_opt trimmed ':' with
          | Some colon_pos -> (
              let key = trim (String.sub trimmed 0 colon_pos) in
              let value =
                trim
                  (String.sub trimmed (colon_pos + 1)
                     (String.length trimmed - colon_pos - 1))
              in
              match key with
              | "description" ->
                  if value = "|" || value = ">" then in_multiline := true
                  else description := value
              | "flags" -> flags := parse_inline_list value
              | "features" -> features := parse_inline_list value
              | "includes" -> includes := parse_inline_list value
              | "negative" ->
                  if value = "" then in_negative := true
                    (* else: inline negative not used in test262 *)
              | _ -> ())
          | None -> ())
      else
        (* Top-level key: value *)
        match String.index_opt trimmed ':' with
        | Some colon_pos -> (
            let key = trim (String.sub trimmed 0 colon_pos) in
            let value =
              trim
                (String.sub trimmed (colon_pos + 1)
                   (String.length trimmed - colon_pos - 1))
            in
            match key with
            | "description" ->
                if value = "|" || value = ">" then in_multiline := true
                else description := value
            | "flags" -> flags := parse_inline_list value
            | "features" -> features := parse_inline_list value
            | "includes" -> includes := parse_inline_list value
            | "negative" -> if value = "" then in_negative := true
            | "info" -> if value = "|" || value = ">" then in_multiline := true
            | "es5id" | "es6id" | "esid" | "author" | "defines" -> () (* skip *)
            | _ -> ())
        | None -> ())
    lines;
  (* Derive test mode and flags from parsed flags list *)
  let mode = ref Script in
  let is_async = ref false in
  let is_raw = ref false in
  List.iter
    (fun flag ->
      match flag with
      | "onlyStrict" -> mode := StrictScript
      | "noStrict" -> mode := NonStrictScript
      | "module" -> mode := Module
      | "raw" -> is_raw := true
      | "async" -> is_async := true
      | "generated" | "CanBlockIsFalse" | "CanBlockIsTrue" | "non-deterministic"
        ->
          () (* ignore *)
      | _ -> ())
    !flags;
  (* If async, auto-include doneprintHandle.js *)
  let includes =
    if !is_async then !includes @ [ "doneprintHandle.js" ] else !includes
  in
  (* Build negative record *)
  let negative =
    match (!neg_phase, !neg_type) with
    | Some phase_str, Some error_type ->
        let phase =
          match phase_str with
          | "parse" -> Parse
          | "resolution" -> Resolution
          | "runtime" -> Runtime
          | other ->
              Stdlib.Printf.eprintf
                "Warning: unknown negative phase '%s' in %s\n" other path;
              Runtime
        in
        Some { phase; error_type }
    | _ -> None
  in
  {
    path;
    description = !description;
    mode = !mode;
    is_async = !is_async;
    is_raw = !is_raw;
    features = !features;
    negative;
    includes;
  }

(** Parse a test file at the given path, returning its config. Returns [None] if
    the file has no frontmatter. *)
let parse_test_file ~test262_root ~relative_path =
  let full_path =
    Filename.concat test262_root (Filename.concat "test" relative_path)
  in
  let contents =
    let ic = open_in full_path in
    let n = in_channel_length ic in
    let s = Bytes.create n in
    really_input ic s 0 n;
    close_in ic;
    Bytes.unsafe_to_string s
  in
  match extract_frontmatter contents with
  | None -> None
  | Some yaml -> Some (parse_frontmatter ~path:relative_path yaml)
