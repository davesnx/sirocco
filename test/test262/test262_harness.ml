(** Load and cache test262 harness files.

    Harness files (assert.js, sta.js, etc.) live in the test262 repo under
    [harness/]. They are loaded once and cached in a hashtable keyed by
    filename. The harness source is prepended to each test before execution. *)

(** Cache of harness file contents: filename -> source string. *)
let harness_cache : (string, string) Hashtbl.t = Hashtbl.create 32

(** Load a harness file from disk or cache. *)
let load_harness_file ~test262_root filename =
  match Hashtbl.find_opt harness_cache filename with
  | Some source -> source
  | None ->
      let path =
        Filename.concat test262_root (Filename.concat "harness" filename)
      in
      let ic = open_in path in
      let n = in_channel_length ic in
      let s = Bytes.create n in
      really_input ic s 0 n;
      close_in ic;
      let source = Bytes.unsafe_to_string s in
      Hashtbl.replace harness_cache filename source;
      source

(** Build the complete harness preamble for a test.

    For non-raw tests, always includes [sta.js] and [assert.js] first, then any
    additional files listed in the test's [includes] field.

    For raw tests, returns the empty string (no harness). *)
let build_preamble ~test262_root (config : Test262_frontmatter.test_config) =
  if config.is_raw then ""
  else
    let buf = Buffer.create 4096 in
    (* Always load sta.js first (defines Test262Error), then assert.js *)
    let sta = load_harness_file ~test262_root "sta.js" in
    Buffer.add_string buf sta;
    Buffer.add_char buf '\n';
    let assert_ = load_harness_file ~test262_root "assert.js" in
    Buffer.add_string buf assert_;
    Buffer.add_char buf '\n';
    (* Then additional includes *)
    List.iter
      (fun filename ->
        (* Don't double-include sta.js or assert.js *)
        if filename <> "sta.js" && filename <> "assert.js" then (
          let source = load_harness_file ~test262_root filename in
          Buffer.add_string buf source;
          Buffer.add_char buf '\n'))
      config.includes;
    Buffer.contents buf

(** Build the complete source to execute for a test.

    Concatenates: harness preamble + optional "use strict" + test source. *)
let build_test_source ~test262_root ~force_strict
    (config : Test262_frontmatter.test_config) =
  let preamble = build_preamble ~test262_root config in
  let test_path =
    Filename.concat test262_root (Filename.concat "test" config.path)
  in
  let ic = open_in test_path in
  let n = in_channel_length ic in
  let s = Bytes.create n in
  really_input ic s 0 n;
  close_in ic;
  let test_source = Bytes.unsafe_to_string s in
  let buf =
    Buffer.create (String.length preamble + String.length test_source + 32)
  in
  Buffer.add_string buf preamble;
  if force_strict then Buffer.add_string buf "\"use strict\";\n";
  Buffer.add_string buf test_source;
  Buffer.contents buf
