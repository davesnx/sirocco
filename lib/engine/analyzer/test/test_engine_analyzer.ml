(** Tests for engine_analyzer library — scope analysis, binding resolution,
    capture detection, TDZ analysis, and VM location assignment. *)

open Engine_analyzer

(* ================================================================== *)
(* Helpers                                                             *)
(* ================================================================== *)

let parse_and_analyze source =
  let ast = Engine_parser.Parse.parse_string_exn source in
  Analyze.analyze ast

let analyze_no_errors source =
  let result = parse_and_analyze source in
  Alcotest.(check int)
    (Printf.sprintf "no errors in: %s" source)
    0
    (List.length result.errors);
  result

(** Find a binding by name in the root scope. *)
let root_binding result name =
  let tree = result.Scope.scope_tree in
  let root = Scope.get_node tree (Scope.root_id tree) in
  Scope.Bindings.find_opt root.bindings name

(** Find a binding by name in scope node [id]. *)
let binding_in_scope result scope_id name =
  let tree = result.Scope.scope_tree in
  let node = Scope.get_node tree scope_id in
  Scope.Bindings.find_opt node.bindings name

let vm_location_to_string = function
  | None -> "None"
  | Some Scope.VGlobal -> "VGlobal"
  | Some (Scope.VArgument i) -> Printf.sprintf "VArgument(%d)" i
  | Some (Scope.VLocalRegister i) -> Printf.sprintf "VLocalRegister(%d)" i
  | Some (Scope.VScope { scope_id; index }) ->
      Printf.sprintf "VScope(%d, %d)" scope_id index
  | Some (Scope.VModuleScope { scope_id; index }) ->
      Printf.sprintf "VModuleScope(%d, %d)" scope_id index
  | Some Scope.VEvalVar -> "VEvalVar"
  | Some Scope.VWithVar -> "VWithVar"

let check_vm_location msg expected actual =
  Alcotest.(check string) msg expected (vm_location_to_string actual)

(* ================================================================== *)
(* Basic variable declarations                                         *)
(* ================================================================== *)

let test_var_declaration () =
  let result = analyze_no_errors "var x = 1;" in
  match root_binding result "x" with
  | Some b ->
      Alcotest.(check bool)
        "is var" true
        (match b.kind with Scope.BVar -> true | _ -> false);
      check_vm_location "var x is VGlobal" "VGlobal" b.vm_location
  | None -> Alcotest.fail "binding 'x' not found"

let test_let_declaration () =
  let result = analyze_no_errors "let y = 2;" in
  match root_binding result "y" with
  | Some b ->
      Alcotest.(check bool)
        "is let" true
        (match b.kind with Scope.BLet -> true | _ -> false);
      (* Let in global scope gets forced to VM scope *)
      Alcotest.(check bool) "force_vm_scope" true b.force_vm_scope
  | None -> Alcotest.fail "binding 'y' not found"

let test_const_declaration () =
  let result = analyze_no_errors "const z = 3;" in
  match root_binding result "z" with
  | Some b ->
      Alcotest.(check bool)
        "is const" true
        (match b.kind with Scope.BConst -> true | _ -> false);
      Alcotest.(check bool) "force_vm_scope" true b.force_vm_scope
  | None -> Alcotest.fail "binding 'z' not found"

(* ================================================================== *)
(* Function declarations and expressions                               *)
(* ================================================================== *)

let test_function_declaration () =
  let result = analyze_no_errors "function foo() {}" in
  match root_binding result "foo" with
  | Some b ->
      Alcotest.(check bool)
        "is function" true
        (match b.kind with Scope.BFunction _ -> true | _ -> false);
      check_vm_location "function foo is VGlobal" "VGlobal" b.vm_location
  | None -> Alcotest.fail "binding 'foo' not found"

let test_function_expression_name () =
  (* Function expression name is scoped inside the function *)
  let result = analyze_no_errors "var f = function myFunc() { myFunc; };" in
  match root_binding result "f" with
  | Some b -> check_vm_location "var f is VGlobal" "VGlobal" b.vm_location
  | None -> Alcotest.fail "binding 'f' not found"

(* ================================================================== *)
(* Scope nesting                                                       *)
(* ================================================================== *)

let test_block_scope () =
  let result = analyze_no_errors "{ let a = 1; }" in
  (* 'a' should NOT be in global scope *)
  (match root_binding result "a" with
  | Some _ -> Alcotest.fail "'a' should not be in global scope"
  | None -> ());
  (* But should be in scope 1 (the block) *)
  match binding_in_scope result 1 "a" with
  | Some b ->
      Alcotest.(check bool)
        "is let" true
        (match b.kind with Scope.BLet -> true | _ -> false)
  | None -> Alcotest.fail "binding 'a' not found in block scope"

let test_var_hoisting () =
  (* var should be hoisted to global scope even when declared in a block *)
  let result = analyze_no_errors "{ var x = 1; }" in
  match root_binding result "x" with
  | Some b -> check_vm_location "hoisted var x" "VGlobal" b.vm_location
  | None -> Alcotest.fail "hoisted binding 'x' not found"

(* ================================================================== *)
(* Capture detection                                                   *)
(* ================================================================== *)

let test_no_capture () =
  let result = analyze_no_errors "var x = 1; x;" in
  match root_binding result "x" with
  | Some b -> Alcotest.(check bool) "not captured" false b.is_captured
  | None -> Alcotest.fail "binding 'x' not found"

let test_closure_capture () =
  let result = analyze_no_errors "var x = 1; function f() { return x; }" in
  match root_binding result "x" with
  | Some b -> Alcotest.(check bool) "is captured" true b.is_captured
  | None -> Alcotest.fail "binding 'x' not found"

let test_nested_capture () =
  let result =
    analyze_no_errors "var x = 1; function f() { function g() { return x; } }"
  in
  match root_binding result "x" with
  | Some b -> Alcotest.(check bool) "is captured (nested)" true b.is_captured
  | None -> Alcotest.fail "binding 'x' not found"

let test_arrow_no_extra_capture () =
  (* Arrow functions don't create a new function boundary for capture detection,
     but their enclosing function does *)
  let result = analyze_no_errors "var x = 1; var f = () => x;" in
  match root_binding result "x" with
  | Some b ->
      (* Arrow is a separate function scope, so x IS captured *)
      Alcotest.(check bool) "arrow captures" true b.is_captured
  | None -> Alcotest.fail "binding 'x' not found"

(* ================================================================== *)
(* Function parameters                                                 *)
(* ================================================================== *)

let test_function_params () =
  let result = analyze_no_errors "function f(a, b, c) {}" in
  (* Parameters should be in the function scope (scope 1) *)
  let check_param name expected_index =
    match binding_in_scope result 1 name with
    | Some b -> (
        match b.vm_location with
        | Some (Scope.VArgument i) ->
            Alcotest.(check int)
              (Printf.sprintf "param %s index" name)
              expected_index i
        | other ->
            Alcotest.fail
              (Printf.sprintf "param %s: expected VArgument, got %s" name
                 (vm_location_to_string other)))
    | None ->
        Alcotest.fail
          (Printf.sprintf "param '%s' not found in function scope" name)
  in
  check_param "a" 0;
  check_param "b" 1;
  check_param "c" 2

(* ================================================================== *)
(* Local registers                                                     *)
(* ================================================================== *)

let test_local_registers () =
  let result = analyze_no_errors "function f() { var a = 1; var b = 2; }" in
  let tree = result.scope_tree in
  let func_scope = Scope.get_node tree 1 in
  Alcotest.(check bool)
    "has local registers" true
    (func_scope.num_local_registers > 0)

(* ================================================================== *)
(* TDZ analysis                                                        *)
(* ================================================================== *)

let test_let_tdz_before_init () =
  (* Using a let variable before its declaration should set needs_tdz_check *)
  let result = analyze_no_errors "function f() { x; let x = 1; }" in
  match binding_in_scope result 1 "x" with
  | Some b -> Alcotest.(check bool) "needs TDZ check" true b.needs_tdz_check
  | None -> Alcotest.fail "binding 'x' not found"

let test_let_no_tdz_after_init () =
  (* Using a let variable after its declaration — no TDZ needed *)
  let result = analyze_no_errors "function f() { let x = 1; x; }" in
  match binding_in_scope result 1 "x" with
  | Some b -> Alcotest.(check bool) "no TDZ check" false b.needs_tdz_check
  | None -> Alcotest.fail "binding 'x' not found"

(* ================================================================== *)
(* Dynamic access (eval/with)                                          *)
(* ================================================================== *)

let test_eval_propagation () =
  let result = analyze_no_errors "var x = 1; eval('x');" in
  let tree = result.scope_tree in
  let root = Scope.get_node tree (Scope.root_id tree) in
  Alcotest.(check bool)
    "supports dynamic access" true root.supports_dynamic_access

let test_with_statement () =
  let result = analyze_no_errors "var o = {}; with (o) { var x = 1; }" in
  let tree = result.scope_tree in
  let root = Scope.get_node tree (Scope.root_id tree) in
  Alcotest.(check bool)
    "supports dynamic access" true root.supports_dynamic_access

(* ================================================================== *)
(* Label validation                                                    *)
(* ================================================================== *)

let test_valid_break_label () =
  let result = parse_and_analyze "outer: for (;;) { break outer; }" in
  Alcotest.(check int) "no errors" 0 (List.length result.errors)

let test_invalid_break_label () =
  (* Flow parser catches invalid break labels at parse time, so we test
     that it raises an exception *)
  let raised =
    try
      let _ = parse_and_analyze "break nonexistent;" in
      false
    with _ -> true
  in
  Alcotest.(check bool) "parse error for invalid label" true raised

let test_valid_continue_label () =
  let result = parse_and_analyze "outer: for (;;) { continue outer; }" in
  Alcotest.(check int) "no errors" 0 (List.length result.errors)

let test_illegal_break () =
  (* Flow parser catches illegal break at parse time *)
  let raised =
    try
      let _ = parse_and_analyze "break;" in
      false
    with _ -> true
  in
  Alcotest.(check bool) "parse error for illegal break" true raised

let test_illegal_continue () =
  (* Flow parser catches illegal continue at parse time *)
  let raised =
    try
      let _ = parse_and_analyze "continue;" in
      false
    with _ -> true
  in
  Alcotest.(check bool) "parse error for illegal continue" true raised

(* ================================================================== *)
(* For loop scoping                                                    *)
(* ================================================================== *)

let test_for_let_scope () =
  let result = analyze_no_errors "for (let i = 0; i < 10; i++) {}" in
  (* 'i' should NOT be in global scope *)
  match root_binding result "i" with
  | Some _ -> Alcotest.fail "'i' should not be in global scope"
  | None -> () (* correct — it's in the for loop's block scope *)

let test_for_var_hoisted () =
  let result = analyze_no_errors "for (var i = 0; i < 10; i++) {}" in
  match root_binding result "i" with
  | Some b -> check_vm_location "for var i is VGlobal" "VGlobal" b.vm_location
  | None -> Alcotest.fail "binding 'i' not found"

(* ================================================================== *)
(* Switch scope                                                        *)
(* ================================================================== *)

let test_switch_let_scope () =
  let result = analyze_no_errors "switch (1) { case 1: let x = 1; break; }" in
  (* 'x' should NOT be in global scope (switch creates its own scope) *)
  match root_binding result "x" with
  | Some _ -> Alcotest.fail "'x' should not be in global scope"
  | None -> ()

(* ================================================================== *)
(* Try/catch scoping                                                   *)
(* ================================================================== *)

let test_catch_param_scope () =
  let result = analyze_no_errors "try {} catch (e) { e; }" in
  (* 'e' should NOT be in global scope *)
  match root_binding result "e" with
  | Some _ -> Alcotest.fail "'e' should not be in global scope"
  | None -> ()

(* ================================================================== *)
(* Import/Export                                                       *)
(* ================================================================== *)

(* Note: imports/exports require module parsing which we may not have.
   We test what we can with the current parser setup. *)

(* ================================================================== *)
(* Class declarations                                                  *)
(* ================================================================== *)

let test_class_declaration () =
  let result = analyze_no_errors "class Foo {}" in
  match root_binding result "Foo" with
  | Some b ->
      Alcotest.(check bool)
        "is class" true
        (match b.kind with Scope.BClass _ -> true | _ -> false)
  | None -> Alcotest.fail "binding 'Foo' not found"

let test_class_with_methods () =
  let result =
    analyze_no_errors
      "class Foo { constructor() {} method() {} get x() {} set x(v) {} }"
  in
  match root_binding result "Foo" with
  | Some _ -> () (* Just check it doesn't crash *)
  | None -> Alcotest.fail "binding 'Foo' not found"

(* ================================================================== *)
(* Implicit this binding                                               *)
(* ================================================================== *)

let test_implicit_this () =
  let result = analyze_no_errors "" in
  match root_binding result "this" with
  | Some b ->
      Alcotest.(check bool)
        "is implicit this" true
        (match b.kind with Scope.BImplicitThis _ -> true | _ -> false)
  | None -> Alcotest.fail "implicit 'this' not found in global scope"

(* ================================================================== *)
(* Full program analysis (no crashes)                                  *)
(* ================================================================== *)

let test_complex_program () =
  let result =
    analyze_no_errors
      {|
      var globalVar = 1;
      let globalLet = 2;
      const CONST = 3;

      function outer(a, b) {
        var local = a + b;
        let blockLet;
        {
          let innerLet = local;
          blockLet = innerLet;
        }
        return function inner() {
          return local + globalVar;
        };
      }

      class MyClass {
        constructor(x) {
          this.x = x;
        }
        method() {
          return this.x;
        }
        static staticMethod() {}
      }

      for (let i = 0; i < 10; i++) {
        if (i > 5) break;
      }

      try {
        throw new Error("test");
      } catch (e) {
        var caught = e;
      } finally {
        var done_ = true;
      }
    |}
  in
  let tree = result.scope_tree in
  Alcotest.(check bool)
    "has multiple scopes" true
    (let root = Scope.get_node tree 0 in
     Scope.Bindings.length root.bindings > 3)

(* ================================================================== *)
(* Parse all 76 existing test files through analysis                   *)
(* ================================================================== *)

let test_analyze_all_test_files () =
  let test_dir = "test" in
  if Sys.file_exists test_dir && Sys.is_directory test_dir then (
    let files = Sys.readdir test_dir in
    let js_files =
      Array.to_list files
      |> List.filter (fun f -> Filename.check_suffix f ".js")
      |> List.sort String.compare
    in
    let pass_count = ref 0 in
    let fail_count = ref 0 in
    List.iter
      (fun file ->
        let path = Filename.concat test_dir file in
        let source = In_channel.with_open_text path In_channel.input_all in
        try
          let _result = parse_and_analyze source in
          incr pass_count
        with exn ->
          incr fail_count;
          Printf.eprintf "FAIL %s: %s\n" file (Printexc.to_string exn))
      js_files;
    Printf.printf "Analyzed %d/%d JS test files\n" !pass_count
      (!pass_count + !fail_count);
    Alcotest.(check int) "all test files analyzed without crash" 0 !fail_count)

(* ================================================================== *)
(* Test suite registration                                             *)
(* ================================================================== *)

let () =
  Alcotest.run "engine_analyzer"
    [
      ( "variable declarations",
        [
          Alcotest.test_case "var" `Quick test_var_declaration;
          Alcotest.test_case "let" `Quick test_let_declaration;
          Alcotest.test_case "const" `Quick test_const_declaration;
        ] );
      ( "functions",
        [
          Alcotest.test_case "declaration" `Quick test_function_declaration;
          Alcotest.test_case "expression name" `Quick
            test_function_expression_name;
          Alcotest.test_case "parameters" `Quick test_function_params;
        ] );
      ( "scoping",
        [
          Alcotest.test_case "block scope" `Quick test_block_scope;
          Alcotest.test_case "var hoisting" `Quick test_var_hoisting;
          Alcotest.test_case "for let scope" `Quick test_for_let_scope;
          Alcotest.test_case "for var hoisted" `Quick test_for_var_hoisted;
          Alcotest.test_case "switch let" `Quick test_switch_let_scope;
          Alcotest.test_case "catch param" `Quick test_catch_param_scope;
        ] );
      ( "captures",
        [
          Alcotest.test_case "no capture" `Quick test_no_capture;
          Alcotest.test_case "closure capture" `Quick test_closure_capture;
          Alcotest.test_case "nested capture" `Quick test_nested_capture;
          Alcotest.test_case "arrow capture" `Quick test_arrow_no_extra_capture;
        ] );
      ( "local registers",
        [ Alcotest.test_case "local registers" `Quick test_local_registers ] );
      ( "TDZ",
        [
          Alcotest.test_case "before init" `Quick test_let_tdz_before_init;
          Alcotest.test_case "after init" `Quick test_let_no_tdz_after_init;
        ] );
      ( "dynamic access",
        [
          Alcotest.test_case "eval propagation" `Quick test_eval_propagation;
          Alcotest.test_case "with statement" `Quick test_with_statement;
        ] );
      ( "labels",
        [
          Alcotest.test_case "valid break label" `Quick test_valid_break_label;
          Alcotest.test_case "invalid break label" `Quick
            test_invalid_break_label;
          Alcotest.test_case "valid continue label" `Quick
            test_valid_continue_label;
          Alcotest.test_case "illegal break" `Quick test_illegal_break;
          Alcotest.test_case "illegal continue" `Quick test_illegal_continue;
        ] );
      ( "classes",
        [
          Alcotest.test_case "declaration" `Quick test_class_declaration;
          Alcotest.test_case "with methods" `Quick test_class_with_methods;
        ] );
      ( "implicit bindings",
        [ Alcotest.test_case "this" `Quick test_implicit_this ] );
      ( "complex programs",
        [
          Alcotest.test_case "complex" `Quick test_complex_program;
          Alcotest.test_case "all test files" `Quick test_analyze_all_test_files;
        ] );
    ]
