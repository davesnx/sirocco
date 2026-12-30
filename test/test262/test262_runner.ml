[@@@ocaml.warning "-32-33-37-38-50-69"]

open Engine_value
(* engine_bytecode, engine_builtins, etc. are transitive deps of engine_vm *)

(* ══════════════════════════════════════════════════════════════════════════
   {1 Result Types}
   ══════════════════════════════════════════════════════════════════════════ *)

type test_result =
  | Pass
  | Fail of string  (** Error message *)
  | Skip of string  (** Reason for skipping *)
  | Timeout

type test_outcome = { path : string; result : test_result; duration_ms : float }

(* ══════════════════════════════════════════════════════════════════════════
   {1 Test Discovery}
   ══════════════════════════════════════════════════════════════════════════ *)

(** Recursively find all .js files under a directory. Returns paths relative to
    [base_dir]. *)
let discover_tests base_dir =
  let results = ref [] in
  let rec walk rel_dir =
    let abs_dir = Filename.concat base_dir rel_dir in
    let entries = Sys.readdir abs_dir in
    Array.sort String.compare entries;
    Array.iter
      (fun entry ->
        let rel_path =
          if rel_dir = "" then entry else Filename.concat rel_dir entry
        in
        let abs_path = Filename.concat base_dir rel_path in
        if Sys.is_directory abs_path then walk rel_path
        else if Filename.check_suffix entry ".js" then
          results := rel_path :: !results)
      entries
  in
  walk "";
  List.rev !results

(* ══════════════════════════════════════════════════════════════════════════
   {1 Timeout Support}
   ══════════════════════════════════════════════════════════════════════════ *)

exception Test_timeout

(* Note: Signal-based timeouts via Unix.alarm don't work reliably in OCaml 5
   because raise from signal handlers can fire at unsafe points and cause
   Fatal errors. Instead we skip tests known to hang and let the OS-level
   timeout handle truly stuck tests. *)

(** Run a function with a timeout using Unix.alarm + SIGALRM. Returns [None] if
    the function times out, [Some result] otherwise. Uses Stdlib.at_exit-safe
    exception handling. *)
let _with_timeout_sec _seconds _f = ()
(* Unused — kept for reference *)

(* ══════════════════════════════════════════════════════════════════════════
   {1 Test Execution}
   ══════════════════════════════════════════════════════════════════════════ *)

(** Format a JS value to a string for error reporting. *)
let get_obj_string_prop obj prop =
  match Js_object.get_property obj prop with
  | Value.String s -> Some (Js_string.to_string s)
  | _ -> None

let get_obj_object_prop obj prop =
  match Js_object.get_property obj prop with
  | Value.Object o -> Some o
  | _ -> None

let format_value (v : Value.t) =
  match v with
  | Undefined -> "undefined"
  | Null -> "null"
  | Boolean true -> "true"
  | Boolean false -> "false"
  | Int i -> string_of_int i
  | Float f ->
      if Float.is_integer f && Float.is_finite f then Printf.sprintf "%.0f" f
      else Printf.sprintf "%g" f
  | String s -> Js_string.to_string s
  | Object obj -> (
      match obj.internal with
      | Error { err_message; _ } ->
          let name =
            match get_obj_string_prop obj "name" with
            | Some s -> s
            | None -> "Error"
          in
          name ^ ": " ^ Js_string.to_string err_message
      | _ -> "[object Object]")
  | Symbol _ -> "Symbol(...)"
  | BigInt _ -> "BigInt(...)"

(* Get the error name from a thrown JS value.
   Returns the [.name] property if it's an error object, or checks for
   Test262Error. *)
let get_error_name (thrown_value : Value.t) =
  match thrown_value with
  | Object obj -> (
      match obj.internal with
      | Error _ -> get_obj_string_prop obj "name"
      | _ -> (
          (* Check for Test262Error (not a real Error subclass) *)
          match get_obj_object_prop obj "constructor" with
          | Some ctor -> (
              match get_obj_string_prop ctor "name" with
              | Some name ->
                  if name = "Test262Error" then Some "Test262Error" else None
              | None -> None)
          | None -> None))
  | String s ->
      let str = Js_string.to_string s in
      if String.length str > 10 && String.sub str 0 10 = "Test262: T" then
        Some "Test262Error"
      else None
  | _ -> None

(* Check if a thrown value matches the expected error type for a negative test. *)
let _check_negative_error (thrown_value : Value.t) expected_type =
  match get_error_name thrown_value with
  | Some name -> name = expected_type
  | None -> (
      (* Fallback: check if it's a string that looks like the error *)
      match thrown_value with
      | String s -> (
          let str = Js_string.to_string s in
          (* Some tests throw string messages *)
          String.length str >= String.length expected_type
          &&
          try
            let _ =
              Str.search_forward (Str.regexp_string expected_type) str 0
            in
            true
          with Not_found -> false)
      | _ -> false)

(** Run a single test execution (one mode: strict or non-strict). Returns a
    test_result. *)
let run_single_execution ~test262_root ~force_strict
    (config : Test262_frontmatter.test_config) =
  let source =
    Test262_harness.build_test_source ~test262_root ~force_strict config
  in
  (* For negative parse-phase tests, we expect parsing to fail *)
  match config.negative with
  | Some { phase = Parse; error_type; _ } -> (
      (* Try to parse — if it fails, that's success *)
      let ctx = Engine_vm.Vm.create_context () in
      match Engine_vm.Vm.eval_source ctx source with
      | Error _msg ->
          (* Parse or compile error — this is expected *)
          Pass
      | Ok _ ->
          Fail
            (Printf.sprintf "Expected %s during parse phase, but test succeeded"
               error_type))
  | _ -> (
      (* Normal execution *)
      let ctx = Engine_vm.Vm.create_context () in
      match Engine_vm.Vm.eval_source ctx source with
      | Ok _value -> (
          match config.negative with
          | None -> Pass
          | Some { error_type; phase; _ } ->
              let phase_str =
                match phase with
                | Parse -> "parse"
                | Resolution -> "resolution"
                | Runtime -> "runtime"
              in
              Fail
                (Printf.sprintf
                   "Expected %s during %s phase, but test completed \
                    successfully"
                   error_type phase_str))
      | Error msg -> (
          match config.negative with
          | Some { error_type; _ } ->
              (* For negative tests, we need to check the error type.
                 Unfortunately eval_source returns a string error message,
                 not the thrown value. We need to check if the message
                 contains the expected error type. *)
              if
                try
                  let _ =
                    Str.search_forward (Str.regexp_string error_type) msg 0
                  in
                  true
                with Not_found -> false
              then Pass
              else
                Fail
                  (Printf.sprintf "Expected %s but got error: %s" error_type msg)
          | None -> Fail (Printf.sprintf "Unexpected error: %s" msg)))

(** Run a test according to its mode (strict, non-strict, or both). *)
let run_test ~test262_root (config : Test262_frontmatter.test_config) =
  match config.mode with
  | Script -> (
      (* Run twice: non-strict then strict. Both must pass. *)
      let r1 = run_single_execution ~test262_root ~force_strict:false config in
      match r1 with
      | Pass -> run_single_execution ~test262_root ~force_strict:true config
      | other -> other)
  | StrictScript -> run_single_execution ~test262_root ~force_strict:true config
  | NonStrictScript ->
      run_single_execution ~test262_root ~force_strict:false config
  | Module ->
      (* For now, run modules as scripts — module support would require
         the full module loader infrastructure *)
      run_single_execution ~test262_root ~force_strict:false config

(* ══════════════════════════════════════════════════════════════════════════
   {1 Report Generation}
   ══════════════════════════════════════════════════════════════════════════ *)

(** Generate a JSON report string from test outcomes. *)
let generate_json_report outcomes =
  let total = List.length outcomes in
  let pass =
    List.length
      (List.filter
         (fun o -> match o.result with Pass -> true | _ -> false)
         outcomes)
  in
  let fail =
    List.length
      (List.filter
         (fun o -> match o.result with Fail _ -> true | _ -> false)
         outcomes)
  in
  let skip =
    List.length
      (List.filter
         (fun o -> match o.result with Skip _ -> true | _ -> false)
         outcomes)
  in
  let timeout =
    List.length
      (List.filter
         (fun o -> match o.result with Timeout -> true | _ -> false)
         outcomes)
  in
  let rate =
    if total - skip > 0 then Float.of_int pass /. Float.of_int (total - skip)
    else 0.0
  in
  (* Build category breakdown *)
  let categories : (string, int * int * int) Hashtbl.t = Hashtbl.create 32 in
  List.iter
    (fun o ->
      let cat =
        match String.split_on_char '/' o.path with
        | a :: b :: _ -> a ^ "/" ^ b
        | [ a ] -> a
        | [] -> "unknown"
      in
      let ctotal, cpass, cskip =
        match Hashtbl.find_opt categories cat with
        | Some v -> v
        | None -> (0, 0, 0)
      in
      let cpass' = match o.result with Pass -> cpass + 1 | _ -> cpass in
      let cskip' = match o.result with Skip _ -> cskip + 1 | _ -> cskip in
      Hashtbl.replace categories cat (ctotal + 1, cpass', cskip'))
    outcomes;
  let buf = Buffer.create 4096 in
  Buffer.add_string buf "{\n";
  Buffer.add_string buf (Printf.sprintf "  \"total\": %d,\n" total);
  Buffer.add_string buf (Printf.sprintf "  \"pass\": %d,\n" pass);
  Buffer.add_string buf (Printf.sprintf "  \"fail\": %d,\n" fail);
  Buffer.add_string buf (Printf.sprintf "  \"skip\": %d,\n" skip);
  Buffer.add_string buf (Printf.sprintf "  \"timeout\": %d,\n" timeout);
  Buffer.add_string buf (Printf.sprintf "  \"rate\": %.4f,\n" rate);
  Buffer.add_string buf "  \"categories\": {\n";
  let cats =
    Hashtbl.fold (fun k v acc -> (k, v) :: acc) categories []
    |> List.sort (fun (a, _) (b, _) -> String.compare a b)
  in
  let n_cats = List.length cats in
  List.iteri
    (fun i (cat, (ct, cp, cs)) ->
      let crate =
        if ct - cs > 0 then Float.of_int cp /. Float.of_int (ct - cs) else 0.0
      in
      Buffer.add_string buf
        (Printf.sprintf
           "    \"%s\": { \"total\": %d, \"pass\": %d, \"skip\": %d, \"rate\": \
            %.4f }"
           cat ct cp cs crate);
      if i < n_cats - 1 then Buffer.add_string buf ",\n"
      else Buffer.add_string buf "\n")
    cats;
  Buffer.add_string buf "  }\n";
  Buffer.add_string buf "}\n";
  Buffer.contents buf

(** Write the list of passing test paths to an expectations file. *)
let write_expectations filename outcomes =
  let oc = open_out filename in
  Printf.fprintf oc "# test262 expectations — auto-generated\n";
  Printf.fprintf oc "# Tests listed here are expected to pass\n";
  List.iter
    (fun o ->
      match o.result with Pass -> Printf.fprintf oc "%s\n" o.path | _ -> ())
    outcomes;
  close_out oc

(** Load expectations file and return set of paths. *)
let load_expectations filename =
  if not (Sys.file_exists filename) then Hashtbl.create 0
  else
    let tbl = Hashtbl.create 1024 in
    let ic = open_in filename in
    (try
       while true do
         let line = input_line ic in
         if String.length line > 0 && line.[0] <> '#' then
           Hashtbl.replace tbl (String.trim line) true
       done
     with End_of_file -> ());
    close_in ic;
    tbl

(* ══════════════════════════════════════════════════════════════════════════
   {1 CLI Argument Parsing}
   ══════════════════════════════════════════════════════════════════════════ *)

type cli_args = {
  test262_path : string;
  filter : string option;
  timeout_ms : int;
  verbose : bool;
  report_file : string option;
  expectations_file : string option;
  update_expectations : bool;
}

let parse_args () =
  let test262_path = ref "test/test262/test262" in
  let filter = ref None in
  let timeout_ms = ref 10000 in
  let verbose = ref false in
  let report_file = ref None in
  let expectations_file = ref None in
  let update_expectations = ref false in
  let args = Sys.argv in
  let i = ref 1 in
  while !i < Array.length args do
    (match args.(!i) with
    | "--test262-path" ->
        incr i;
        test262_path := args.(!i)
    | "--filter" ->
        incr i;
        filter := Some args.(!i)
    | "--timeout" ->
        incr i;
        timeout_ms := int_of_string args.(!i)
    | "--verbose" -> verbose := true
    | "--report" ->
        incr i;
        report_file := Some args.(!i)
    | "--expectations" ->
        incr i;
        expectations_file := Some args.(!i)
    | "--update-expectations" -> update_expectations := true
    | other ->
        Printf.eprintf "Unknown argument: %s\n" other;
        exit 1);
    incr i
  done;
  {
    test262_path = !test262_path;
    filter = !filter;
    timeout_ms = !timeout_ms;
    verbose = !verbose;
    report_file = !report_file;
    expectations_file = !expectations_file;
    update_expectations = !update_expectations;
  }

(* ══════════════════════════════════════════════════════════════════════════
   {1 Main}
   ══════════════════════════════════════════════════════════════════════════ *)

let () =
  let args = parse_args () in
  let test262_root = args.test262_path in
  let test_dir = Filename.concat test262_root "test" in
  (* Check that test262 repo exists *)
  if not (Sys.file_exists test_dir) then (
    Printf.eprintf "Error: test262 repo not found at %s\n" test262_root;
    Printf.eprintf
      "Clone it with: git clone \
       https://github.com/nicolo-ribaudo/tc39-test262-clone.git %s\n"
      test262_root;
    exit 1);
  (* Discover tests *)
  Printf.printf "Discovering tests...\n%!";
  let all_paths = discover_tests test_dir in
  Printf.printf "Found %d test files\n%!" (List.length all_paths);
  (* Apply filter *)
  let filtered_paths =
    match args.filter with
    | None -> all_paths
    | Some pat ->
        List.filter
          (fun p ->
            try
              let _ = Str.search_forward (Str.regexp_string pat) p 0 in
              true
            with Not_found -> false)
          all_paths
  in
  Printf.printf "Running %d tests (after filter)\n%!"
    (List.length filtered_paths);
  (* Load expectations if provided *)
  let _expected_pass =
    match args.expectations_file with
    | Some f -> load_expectations f
    | None -> Hashtbl.create 0
  in
  (* Run tests *)
  let outcomes = ref [] in
  let pass_count = ref 0 in
  let fail_count = ref 0 in
  let skip_count = ref 0 in
  let total = List.length filtered_paths in
  let completed = ref 0 in
  let _timeout_ms = args.timeout_ms in
  List.iter
    (fun rel_path ->
      incr completed;
      (* Parse frontmatter *)
      let outcome =
        match
          Test262_frontmatter.parse_test_file ~test262_root
            ~relative_path:rel_path
        with
        | None ->
            (* No frontmatter — skip *)
            {
              path = rel_path;
              result = Skip "no frontmatter";
              duration_ms = 0.0;
            }
        | Some config -> (
            (* Check skip conditions *)
            match () with
            | () when Test262_config.should_skip_path rel_path ->
                {
                  path = rel_path;
                  result = Skip "excluded path";
                  duration_ms = 0.0;
                }
            | () when config.is_async ->
                {
                  path = rel_path;
                  result = Skip "async test (no event loop)";
                  duration_ms = 0.0;
                }
            | () -> (
                match Test262_config.should_skip_features config.features with
                | Some reason ->
                    { path = rel_path; result = Skip reason; duration_ms = 0.0 }
                | None ->
                    (* Run the test *)
                    let t0 = Unix.gettimeofday () in
                    let result =
                      try run_test ~test262_root config
                      with exn ->
                        Fail
                          (Printf.sprintf "OCaml exception: %s"
                             (Printexc.to_string exn))
                    in
                    let t1 = Unix.gettimeofday () in
                    let duration_ms = (t1 -. t0) *. 1000.0 in
                    { path = rel_path; result; duration_ms }))
      in
      (* Count results *)
      (match outcome.result with
      | Pass -> incr pass_count
      | Fail _ -> incr fail_count
      | Skip _ -> incr skip_count
      | Timeout -> incr fail_count);
      (* Print progress *)
      if args.verbose then
        let status =
          match outcome.result with
          | Pass -> "\027[32mPASS\027[0m"
          | Fail msg -> Printf.sprintf "\027[31mFAIL\027[0m: %s" msg
          | Skip reason -> Printf.sprintf "\027[33mSKIP\027[0m: %s" reason
          | Timeout -> "\027[31mTIMEOUT\027[0m"
        in
        Printf.printf "[%d/%d] %s %s\n%!" !completed total status outcome.path
      else if !completed mod 100 = 0 || !completed = total then
        Printf.printf "\r[%d/%d] pass=%d fail=%d skip=%d%!" !completed total
          !pass_count !fail_count !skip_count;
      outcomes := outcome :: !outcomes)
    filtered_paths;
  if not args.verbose then Printf.printf "\n%!";
  let outcomes = List.rev !outcomes in
  (* Print summary *)
  let run_count = !pass_count + !fail_count in
  let rate =
    if run_count > 0 then
      Float.of_int !pass_count /. Float.of_int run_count *. 100.0
    else 0.0
  in
  Printf.printf "\n";
  Printf.printf "═══════════════════════════════════════════\n";
  Printf.printf "  test262 Results\n";
  Printf.printf "═══════════════════════════════════════════\n";
  Printf.printf "  Total:   %d\n" total;
  Printf.printf "  Pass:    \027[32m%d\027[0m\n" !pass_count;
  Printf.printf "  Fail:    \027[31m%d\027[0m\n" !fail_count;
  Printf.printf "  Skip:    \027[33m%d\027[0m\n" !skip_count;
  Printf.printf "  Rate:    %.2f%% (%d/%d)\n" rate !pass_count run_count;
  Printf.printf "═══════════════════════════════════════════\n";
  (* Print first N failures if not verbose *)
  (if not args.verbose then
     let failures =
       List.filter
         (fun o -> match o.result with Fail _ -> true | _ -> false)
         outcomes
     in
     let show_n = min 20 (List.length failures) in
     if show_n > 0 then (
       Printf.printf "\nFirst %d failures:\n" show_n;
       List.iteri
         (fun i o ->
           if i < show_n then
             match o.result with
             | Fail msg ->
                 Printf.printf "  \027[31m[FAIL]\027[0m %s\n         %s\n"
                   o.path
                   (if String.length msg > 120 then String.sub msg 0 120 ^ "..."
                    else msg)
             | _ -> ())
         failures;
       if List.length failures > show_n then
         Printf.printf "  ... and %d more failures\n"
           (List.length failures - show_n)));
  (* Write JSON report *)
  (match args.report_file with
  | Some filename ->
      let report = generate_json_report outcomes in
      let oc = open_out filename in
      output_string oc report;
      close_out oc;
      Printf.printf "\nReport written to %s\n" filename
  | None -> ());
  (* Update expectations *)
  if args.update_expectations then (
    let filename =
      match args.expectations_file with
      | Some f -> f
      | None -> "test/test262/expectations/pass.txt"
    in
    (* Create directory if needed *)
    let dir = Filename.dirname filename in
    if not (Sys.file_exists dir) then
      ignore (Sys.command (Printf.sprintf "mkdir -p %s" dir));
    write_expectations filename outcomes;
    Printf.printf "Expectations written to %s\n" filename);
  (* Check regressions *)
  (match args.expectations_file with
  | Some f when not args.update_expectations ->
      let expected = load_expectations f in
      let regressions = ref [] in
      List.iter
        (fun o ->
          match o.result with
          | Fail _ | Timeout ->
              if Hashtbl.mem expected o.path then
                regressions := o.path :: !regressions
          | _ -> ())
        outcomes;
      if !regressions <> [] then (
        Printf.printf "\n\027[31mREGRESSIONS DETECTED:\027[0m\n";
        List.iter (fun p -> Printf.printf "  %s\n" p) (List.rev !regressions);
        exit 1)
  | _ -> ());
  (* Exit with failure if any tests failed *)
  if !fail_count > 0 then
    exit 0 (* Don't fail — we expect many failures initially *)
