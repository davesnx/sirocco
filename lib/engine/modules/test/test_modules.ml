(** Tests for the module system (Phase 7). *)

open Engine_value
open Engine_modules

(* ================================================================== *)
(* Helpers                                                             *)
(* ================================================================== *)

let fixtures_dir =
  (* Find the fixtures directory relative to the test executable *)
  let rec find_root dir =
    if Stdlib.Sys.file_exists (Stdlib.Filename.concat dir "dune-project") then
      dir
    else
      let parent = Stdlib.Filename.dirname dir in
      if String.equal parent dir then failwith "Cannot find project root"
      else find_root parent
  in
  let root = find_root (Stdlib.Sys.getcwd ()) in
  Stdlib.Filename.concat root "lib/engine/modules/test/fixtures"

let run_module_file path =
  let ctx = Engine_vm.Vm.create_context () in
  let loader = Module_loader.create ~base_path:(Stdlib.Filename.dirname path) in
  Module_executor.run_module ctx loader ~entry_path:path

let fixture path = Stdlib.Filename.concat fixtures_dir path

let format_value (v : Value.t) =
  match v with
  | Undefined -> "undefined"
  | Null -> "null"
  | Boolean true -> "true"
  | Boolean false -> "false"
  | Int i -> Stdlib.string_of_int i
  | Float f -> Stdlib.Printf.sprintf "%g" f
  | String s -> Js_string.to_string s
  | Object obj -> (
      match obj.internal with
      | Error { err_message; _ } ->
          Stdlib.Printf.sprintf "Error: %s" (Js_string.to_string err_message)
      | _ -> (
          (* Check if it's a namespace object *)
          match Js_object.get_property obj "@@toStringTag" with
          | String s when String.equal (Js_string.to_string s) "Module" ->
              "[Module Namespace]"
          | _ -> "[object Object]"))
  | _ -> "<value>"

(** Run a module and extract an export property from its namespace object. *)
let get_module_export path export_name =
  match run_module_file (fixture path) with
  | Ok (Object ns) ->
      let v = Js_object.get_property ns export_name in
      Ok v
  | Ok v ->
      Error
        (Stdlib.Printf.sprintf "Expected namespace object, got %s"
           (format_value v))
  | Error e ->
      Error (Stdlib.Printf.sprintf "Module %s failed: %s" path (format_value e))

let assert_module_export path export_name expected_value =
  match get_module_export path export_name with
  | Ok v ->
      Alcotest.(check string)
        (Stdlib.Printf.sprintf "%s.%s" path export_name)
        expected_value (format_value v)
  | Error e -> Alcotest.fail e

let _assert_module_error path expected_substr =
  match run_module_file (fixture path) with
  | Ok _ -> Alcotest.fail (Stdlib.Printf.sprintf "Expected error for %s" path)
  | Error e ->
      let msg = format_value e in
      if not (String.is_substring msg ~substring:expected_substr) then
        Alcotest.fail
          (Stdlib.Printf.sprintf "Expected error containing '%s', got: %s"
             expected_substr msg)

(* ================================================================== *)
(* Module Record Tests                                                 *)
(* ================================================================== *)

let test_extract_entries () =
  let source =
    {|
    import { add } from './math.mjs';
    import greet from './greet.mjs';
    export var x = 10;
    export function foo() { return 1; }
    export { add as myAdd };
    export default 42;
  |}
  in
  let options = Engine_parser.Parse.{ module_ = true } in
  match Engine_parser.Parse.parse_string ~options source with
  | Error _ -> Alcotest.fail "Parse failed"
  | Ok ast ->
      let requested, imports, local_exports, indirect_exports, star_exports =
        Module_record.extract_entries ast
      in
      (* Check requested modules *)
      Alcotest.(check int) "num requested" 2 (Array.length requested);
      (* Check imports *)
      Alcotest.(check int) "num imports" 2 (Array.length imports);
      (* Check local exports: x, foo, add (as myAdd), default *)
      Alcotest.(check int) "num local exports" 4 (Array.length local_exports);
      (* Check no indirect or star exports *)
      Alcotest.(check int)
        "num indirect exports" 0
        (Array.length indirect_exports);
      Alcotest.(check int) "num star exports" 0 (Array.length star_exports)

let test_extract_star_exports () =
  let source =
    {|
    export * from './a.mjs';
    export * from './b.mjs';
  |}
  in
  let options = Engine_parser.Parse.{ module_ = true } in
  match Engine_parser.Parse.parse_string ~options source with
  | Error _ -> Alcotest.fail "Parse failed"
  | Ok ast ->
      let requested, _, _, _, star_exports =
        Module_record.extract_entries ast
      in
      Alcotest.(check int) "num requested" 2 (Array.length requested);
      Alcotest.(check int) "num star exports" 2 (Array.length star_exports)

let test_extract_indirect_exports () =
  let source =
    {|
    export { x } from './source.mjs';
    export { y as z } from './other.mjs';
  |}
  in
  let options = Engine_parser.Parse.{ module_ = true } in
  match Engine_parser.Parse.parse_string ~options source with
  | Error _ -> Alcotest.fail "Parse failed"
  | Ok ast ->
      let _, _, _, indirect_exports, _ = Module_record.extract_entries ast in
      Alcotest.(check int)
        "num indirect exports" 2
        (Array.length indirect_exports);
      Alcotest.(check string)
        "first indirect export name" "x" indirect_exports.(0).ine_export_name;
      Alcotest.(check string)
        "second indirect export name" "z" indirect_exports.(1).ine_export_name

(* ================================================================== *)
(* Module Resolution Tests                                             *)
(* ================================================================== *)

let test_resolve_relative () =
  let result =
    Module_linker.resolve_specifier ~referrer:(fixture "basic/main.mjs")
      ~specifier:"./math.mjs"
  in
  match result with
  | Ok path ->
      Alcotest.(check bool)
        "ends with math.mjs" true
        (String.is_suffix path ~suffix:"math.mjs")
  | Error e -> Alcotest.fail e

let test_resolve_parent () =
  let result =
    Module_linker.resolve_specifier ~referrer:(fixture "basic/main.mjs")
      ~specifier:"../default_export/greet.mjs"
  in
  match result with
  | Ok path ->
      Alcotest.(check bool)
        "ends with greet.mjs" true
        (String.is_suffix path ~suffix:"greet.mjs")
  | Error e -> Alcotest.fail e

let test_resolve_bare_specifier_error () =
  let result =
    Module_linker.resolve_specifier ~referrer:(fixture "basic/main.mjs")
      ~specifier:"lodash"
  in
  match result with
  | Ok _ -> Alcotest.fail "Expected error for bare specifier"
  | Error msg ->
      Alcotest.(check bool)
        "error message mentions bare specifier" true
        (String.is_substring msg ~substring:"bare specifier")

(* ================================================================== *)
(* Module Loading Tests                                                *)
(* ================================================================== *)

let test_load_single_module () =
  let loader = Module_loader.create ~base_path:fixtures_dir in
  match Module_loader.load loader ~entry_path:(fixture "basic/math.mjs") with
  | Ok m ->
      Alcotest.(check int)
        "has 0 dependencies" 0
        (Array.length m.requested_modules);
      Alcotest.(check int)
        "has local exports" 2
        (Array.length m.local_export_entries);
      Alcotest.(check bool)
        "state is Unlinked" true
        (match m.state with Module_record.Unlinked -> true | _ -> false)
  | Error e -> Alcotest.fail e

let test_load_module_graph () =
  let loader = Module_loader.create ~base_path:fixtures_dir in
  match Module_loader.load loader ~entry_path:(fixture "basic/main.mjs") with
  | Ok m ->
      Alcotest.(check int)
        "has 1 dependency" 1
        (Array.length m.requested_modules);
      Alcotest.(check bool)
        "dependency loaded" true
        (Option.is_some m.loaded_modules.(0))
  | Error e -> Alcotest.fail e

let test_module_cache () =
  let loader = Module_loader.create ~base_path:fixtures_dir in
  let _ = Module_loader.load loader ~entry_path:(fixture "basic/math.mjs") in
  let _ = Module_loader.load loader ~entry_path:(fixture "basic/math.mjs") in
  Alcotest.(check int)
    "cache has 1 entry" 1
    (Hashtbl.length loader.module_cache)

(* ================================================================== *)
(* Module Linking Tests                                                *)
(* ================================================================== *)

let test_link_basic () =
  let loader = Module_loader.create ~base_path:fixtures_dir in
  match Module_loader.load loader ~entry_path:(fixture "basic/main.mjs") with
  | Error e -> Alcotest.fail e
  | Ok m -> (
      match Module_linker.link m with
      | Error e -> Alcotest.fail e
      | Ok () ->
          Alcotest.(check bool)
            "state is Linked" true
            (match m.state with Module_record.Linked -> true | _ -> false);
          Alcotest.(check bool)
            "module env exists" true
            (Option.is_some m.module_env))

let test_link_star_exports () =
  let loader = Module_loader.create ~base_path:fixtures_dir in
  match
    Module_loader.load loader ~entry_path:(fixture "star_export/main.mjs")
  with
  | Error e -> Alcotest.fail e
  | Ok m -> (
      match Module_linker.link m with
      | Error e -> Alcotest.fail e
      | Ok () ->
          Alcotest.(check bool)
            "state is Linked" true
            (match m.state with Module_record.Linked -> true | _ -> false))

(* ================================================================== *)
(* Full Integration Tests (load + link + evaluate)                     *)
(* ================================================================== *)

(* These are the most important tests — they verify the full module pipeline *)

let test_eval_basic_named_import () =
  assert_module_export "basic/main.mjs" "result" "5"

let test_eval_basic_pi () = assert_module_export "basic/main.mjs" "pi" "3.14"

let test_eval_default_import () =
  assert_module_export "default_export/main.mjs" "result" "hello world"

let test_eval_re_export () =
  assert_module_export "re_export/main.mjs" "result" "42"

let test_eval_star_export () =
  assert_module_export "star_export/main.mjs" "result" "3"

let test_eval_namespace_import () =
  assert_module_export "namespace/main.mjs" "result" "30"

let test_eval_circular () =
  (* In circular dependency: b imports a_value from a.
     b evaluates first (dependency order), so when b runs,
     a_value is undefined. Then a evaluates and can see b_value='b'. *)
  assert_module_export "circular/a.mjs" "combined" "ab"

(* ================================================================== *)
(* Module Namespace Object Tests                                       *)
(* ================================================================== *)

let test_namespace_object () =
  let ctx = Engine_vm.Vm.create_context () in
  let loader = Module_loader.create ~base_path:fixtures_dir in
  match
    Module_executor.run_module ctx loader ~entry_path:(fixture "basic/math.mjs")
  with
  | Ok (Object ns) ->
      (* Check that the namespace has the exported names *)
      let add_val = Js_object.get_property ns "add" in
      Alcotest.(check bool)
        "add is a function" true
        (match add_val with
        | Object o -> ( match o.internal with Function _ -> true | _ -> false)
        | _ -> false);
      let pi_val = Js_object.get_property ns "PI" in
      Alcotest.(check string) "PI value" "3.14" (format_value pi_val)
  | Ok _ -> Alcotest.fail "Expected namespace object"
  | Error e ->
      Alcotest.fail (Stdlib.Printf.sprintf "Module failed: %s" (format_value e))

(* ================================================================== *)
(* get_exported_names Tests                                            *)
(* ================================================================== *)

let test_get_exported_names () =
  let loader = Module_loader.create ~base_path:fixtures_dir in
  match Module_loader.load loader ~entry_path:(fixture "basic/math.mjs") with
  | Error e -> Alcotest.fail e
  | Ok m ->
      let names = Module_record.get_exported_names m in
      Alcotest.(check int) "2 exports" 2 (List.length names);
      Alcotest.(check bool)
        "has add" true
        (List.exists names ~f:(String.equal "add"));
      Alcotest.(check bool)
        "has PI" true
        (List.exists names ~f:(String.equal "PI"))

let test_get_exported_names_star () =
  let loader = Module_loader.create ~base_path:fixtures_dir in
  match
    Module_loader.load loader ~entry_path:(fixture "star_export/star.mjs")
  with
  | Error e -> Alcotest.fail e
  | Ok m ->
      let names = Module_record.get_exported_names m in
      Alcotest.(check int) "2 star exports" 2 (List.length names);
      Alcotest.(check bool)
        "has a" true
        (List.exists names ~f:(String.equal "a"));
      Alcotest.(check bool)
        "has b" true
        (List.exists names ~f:(String.equal "b"))

(* ================================================================== *)
(* Live Binding Tests                                                  *)
(* ================================================================== *)

let test_live_binding_before () =
  assert_module_export "live_binding/main.mjs" "before" "0"

let test_live_binding_after () =
  assert_module_export "live_binding/main.mjs" "after" "1"

(* ================================================================== *)
(* JSON Module Tests                                                   *)
(* ================================================================== *)

let test_json_module_name () =
  assert_module_export "json_module/main.mjs" "name" "sirocco"

let test_json_module_version () =
  assert_module_export "json_module/main.mjs" "version" "1"

let test_json_module_debug () =
  assert_module_export "json_module/main.mjs" "debug" "true"

(* ================================================================== *)
(* Dynamic Import Tests                                                *)
(* ================================================================== *)

let test_dynamic_import_greeting () =
  assert_module_export "dynamic_import/main.mjs" "greeting" "hello world"

let test_dynamic_import_version () =
  assert_module_export "dynamic_import/main.mjs" "ver" "42"

(* ================================================================== *)
(* import.meta Tests                                                   *)
(* ================================================================== *)

let test_import_meta_url () =
  match get_module_export "import_meta/main.mjs" "url" with
  | Ok (Value.String s) ->
      let v = Js_string.to_string s in
      Alcotest.(check bool)
        "url starts with file://" true
        (String.is_prefix v ~prefix:"file://");
      Alcotest.(check bool)
        "url ends with main.mjs" true
        (String.is_suffix v ~suffix:"import_meta/main.mjs")
  | Ok v ->
      Alcotest.fail
        (Stdlib.Printf.sprintf "Expected string, got %s" (format_value v))
  | Error e -> Alcotest.fail e

let test_import_meta_dirname () =
  match get_module_export "import_meta/main.mjs" "dirname" with
  | Ok (Value.String s) ->
      let v = Js_string.to_string s in
      Alcotest.(check bool)
        "dirname ends with import_meta" true
        (String.is_suffix v ~suffix:"import_meta")
  | Ok v ->
      Alcotest.fail
        (Stdlib.Printf.sprintf "Expected string, got %s" (format_value v))
  | Error e -> Alcotest.fail e

let test_import_meta_filename () =
  match get_module_export "import_meta/main.mjs" "filename" with
  | Ok (Value.String s) ->
      let v = Js_string.to_string s in
      Alcotest.(check bool)
        "filename ends with main.mjs" true
        (String.is_suffix v ~suffix:"import_meta/main.mjs")
  | Ok v ->
      Alcotest.fail
        (Stdlib.Printf.sprintf "Expected string, got %s" (format_value v))
  | Error e -> Alcotest.fail e

(* ================================================================== *)
(* Test Runner                                                         *)
(* ================================================================== *)

let () =
  Alcotest.run "modules"
    [
      ( "record",
        [
          Alcotest.test_case "extract entries" `Quick test_extract_entries;
          Alcotest.test_case "extract star exports" `Quick
            test_extract_star_exports;
          Alcotest.test_case "extract indirect exports" `Quick
            test_extract_indirect_exports;
          Alcotest.test_case "get exported names" `Quick test_get_exported_names;
          Alcotest.test_case "get exported names star" `Quick
            test_get_exported_names_star;
        ] );
      ( "resolution",
        [
          Alcotest.test_case "resolve relative" `Quick test_resolve_relative;
          Alcotest.test_case "resolve parent" `Quick test_resolve_parent;
          Alcotest.test_case "resolve bare error" `Quick
            test_resolve_bare_specifier_error;
        ] );
      ( "loading",
        [
          Alcotest.test_case "load single" `Quick test_load_single_module;
          Alcotest.test_case "load graph" `Quick test_load_module_graph;
          Alcotest.test_case "cache" `Quick test_module_cache;
        ] );
      ( "linking",
        [
          Alcotest.test_case "basic" `Quick test_link_basic;
          Alcotest.test_case "star exports" `Quick test_link_star_exports;
        ] );
      ( "evaluation",
        [
          Alcotest.test_case "basic named import" `Quick
            test_eval_basic_named_import;
          Alcotest.test_case "basic PI import" `Quick test_eval_basic_pi;
          Alcotest.test_case "default import" `Quick test_eval_default_import;
          Alcotest.test_case "re-export" `Quick test_eval_re_export;
          Alcotest.test_case "star export" `Quick test_eval_star_export;
          Alcotest.test_case "namespace import" `Quick
            test_eval_namespace_import;
          Alcotest.test_case "circular" `Quick test_eval_circular;
        ] );
      ( "namespace",
        [ Alcotest.test_case "namespace object" `Quick test_namespace_object ]
      );
      ( "live_binding",
        [
          Alcotest.test_case "before increment" `Quick test_live_binding_before;
          Alcotest.test_case "after increment" `Quick test_live_binding_after;
        ] );
      ( "json_module",
        [
          Alcotest.test_case "name" `Quick test_json_module_name;
          Alcotest.test_case "version" `Quick test_json_module_version;
          Alcotest.test_case "debug" `Quick test_json_module_debug;
        ] );
      ( "dynamic_import",
        [
          Alcotest.test_case "greeting" `Quick test_dynamic_import_greeting;
          Alcotest.test_case "version" `Quick test_dynamic_import_version;
        ] );
      ( "import_meta",
        [
          Alcotest.test_case "url" `Quick test_import_meta_url;
          Alcotest.test_case "dirname" `Quick test_import_meta_dirname;
          Alcotest.test_case "filename" `Quick test_import_meta_filename;
        ] );
    ]
