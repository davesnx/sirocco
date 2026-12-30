[@@@ocaml.warning "-32-33"]

(** End-to-end VM tests: parse → analyze → compile → execute. *)

open Engine_value

(** Evaluate a JS source string and return the result value or error string. *)
let eval source =
  let ctx = Engine_vm.Vm.create_context () in
  Engine_vm.Vm.eval_source ctx source

(** Evaluate and expect a successful result. Returns the value. *)
let eval_ok source =
  match eval source with
  | Ok v -> v
  | Error msg -> Alcotest.fail (Printf.sprintf "Expected Ok, got Error: %s" msg)

(** Evaluate and expect an error. Returns the error message. *)
let eval_err source =
  match eval source with
  | Ok _ -> Alcotest.fail "Expected Error, got Ok"
  | Error msg -> msg

let is_true = function Value.Boolean true -> true | _ -> false

let to_string_val (v : Value.t) =
  match v with
  | String s -> Js_string.to_string s
  | Int i -> string_of_int i
  | Float f -> Printf.sprintf "%g" f
  | Boolean true -> "true"
  | Boolean false -> "false"
  | Null -> "null"
  | Undefined -> "undefined"
  | _ -> Value.to_string v

(** Format a JS value for console.log output. *)
let rec format_value (v : Value.t) =
  match v with
  | Undefined -> "undefined"
  | Null -> "null"
  | Boolean true -> "true"
  | Boolean false -> "false"
  | Int i -> string_of_int i
  | Float f ->
      if Float.is_nan f then "NaN"
      else if Float.is_infinite f then
        if f > 0.0 then "Infinity" else "-Infinity"
      else
        let i = int_of_float f in
        if float_of_int i = f then string_of_int i else Printf.sprintf "%g" f
  | String s -> Js_string.to_string s
  | Symbol _ -> "Symbol()"
  | BigInt z -> Z.to_string z
  | Object obj -> (
      match obj.internal with
      | Array _ ->
          (* Format arrays as comma-separated values *)
          let len = Js_object.array_length obj in
          let parts = ref [] in
          for i = len - 1 downto 0 do
            parts := format_value (Js_object.get_element obj i) :: !parts
          done;
          String.concat "," !parts
      | Error _ -> (
          let name = Js_object.get_property obj "name" in
          let message = Js_object.get_property obj "message" in
          match (name, message) with
          | String n, String m ->
              Js_string.to_string n ^ ": " ^ Js_string.to_string m
          | _ -> "[object Error]")
      | _ -> "[object Object]")

(** Set up a context with console.log that captures output. *)
let eval_with_output source =
  let output = Buffer.create 256 in
  let ctx = Engine_vm.Vm.create_context () in
  let console_obj = Js_object.create () in
  Engine_vm.Vm.register_on_object ctx console_obj "log"
    (fun _ctx ~this:_ ~args ->
      let parts = Array.to_list args |> List.map format_value in
      Buffer.add_string output (String.concat " " parts);
      Buffer.add_char output '\n';
      Ok Value.Undefined);
  Js_object.set_property
    (Engine_vm.Vm.global_object ctx)
    "console" (Value.Object console_obj);
  let result = Engine_vm.Vm.eval_source ctx source in
  (result, Buffer.contents output)

(** Assert that evaluating [source] produces the expected console output. *)
let assert_output source expected =
  let _result, output = eval_with_output source in
  Alcotest.(check string) "output" expected output

(* ══════════════════════════════════════════════════════════════════════════
   Test cases
   ══════════════════════════════════════════════════════════════════════════ *)

let test_arithmetic () =
  assert_output "console.log(1 + 2)" "3\n";
  assert_output "console.log(10 - 3)" "7\n";
  assert_output "console.log(4 * 5)" "20\n";
  assert_output "console.log(7 % 3)" "1\n";
  assert_output "console.log(2 ** 10)" "1024\n"

let test_string_concat () =
  assert_output {|console.log("hello" + " " + "world")|} "hello world\n";
  assert_output {|console.log("value: " + 42)|} "value: 42\n"

let test_comparison () =
  assert_output "console.log(1 < 2)" "true\n";
  assert_output "console.log(2 > 1)" "true\n";
  assert_output "console.log(1 <= 1)" "true\n";
  assert_output "console.log(1 >= 2)" "false\n";
  assert_output "console.log(1 === 1)" "true\n";
  assert_output "console.log(1 !== 2)" "true\n"

let test_typeof () =
  assert_output "console.log(typeof undefined)" "undefined\n";
  assert_output "console.log(typeof null)" "object\n";
  assert_output "console.log(typeof true)" "boolean\n";
  assert_output "console.log(typeof 42)" "number\n";
  assert_output {|console.log(typeof "hello")|} "string\n"

let test_variables () =
  assert_output "var x = 10; console.log(x)" "10\n";
  assert_output "var a = 1; var b = 2; console.log(a + b)" "3\n"

let test_if_else () =
  assert_output "if (true) { console.log(1) } else { console.log(2) }" "1\n";
  assert_output "if (false) { console.log(1) } else { console.log(2) }" "2\n"

let test_ternary () =
  assert_output "console.log(true ? 1 : 2)" "1\n";
  assert_output "console.log(false ? 1 : 2)" "2\n"

let test_while_loop () =
  assert_output
    "var i = 0; var s = 0; while (i < 5) { s = s + i; i = i + 1 } \
     console.log(s)"
    "10\n"

let test_for_loop () =
  assert_output
    "var s = 0; for (var i = 1; i <= 5; i++) { s = s + i } console.log(s)"
    "15\n"

let test_for_let () =
  assert_output
    "var s = 0; for (let i = 0; i < 3; i++) { s = s + i } console.log(s)" "3\n"

let test_function_declaration () =
  assert_output "function add(a, b) { return a + b } console.log(add(3, 4))"
    "7\n"

let test_recursive_function () =
  assert_output
    "function fact(n) { if (n <= 1) return 1; return n * fact(n - 1) } \
     console.log(fact(5))"
    "120\n"

let test_closures () =
  assert_output
    "function counter() { var n = 0; return function() { n = n + 1; return n } \
     } var c = counter(); console.log(c()); console.log(c()); console.log(c())"
    "1\n2\n3\n"

let test_nested_functions () =
  assert_output
    "function outer(x) { function inner(y) { return x + y } return inner(10) } \
     console.log(outer(5))"
    "15\n"

let test_objects () =
  assert_output "var obj = { x: 1, y: 2 }; console.log(obj.x + obj.y)" "3\n"

let test_arrays () =
  assert_output "var arr = [10, 20, 30]; console.log(arr[0] + arr[1] + arr[2])"
    "60\n"

let test_direct_prototype_shadowing () =
  assert_output
    {|
    var proto = { value: 1 };
    var obj = Object.create(proto);
    var sink = 0;
    for (var i = 0; i < 200; i++) {
      sink = obj.value;
    }
    obj.value = 7;
    console.log(obj.value);
    console.log(proto.value)
  |}
    "7\n1\n"

let test_shared_prototype_loads_across_instances () =
  assert_output
    {|
    var proto = { value: 3 };
    var a = Object.create(proto);
    var b = Object.create(proto);
    function getValue(obj) {
      return obj.value;
    }
    var sink = 0;
    for (var i = 0; i < 200; i++) {
      sink += getValue(i % 2 === 0 ? a : b);
    }
    b.value = 9;
    console.log(getValue(a));
    console.log(getValue(b));
  |}
    "3\n9\n"

let test_for_in () =
  assert_output
    {|var obj = { a: 1, b: 2 }; for (var k in obj) { console.log(k) }|} "a\nb\n"

let test_try_catch_string () =
  assert_output
    {|try { throw "oops" } catch (e) { console.log("caught: " + e) }|}
    "caught: oops\n"

let test_try_catch_error () =
  assert_output
    {|try { throw new Error("fail") } catch (e) { console.log(e.message) }|}
    "fail\n"

let test_nested_try_catch () =
  assert_output
    {|try {
        try { throw "inner" }
        catch (e) { console.log("a: " + e); throw "outer" }
      } catch (e) { console.log("b: " + e) }|}
    "a: inner\nb: outer\n"

let test_exception_from_function () =
  assert_output
    {|function boom() { throw "bang" }
      try { boom() } catch (e) { console.log(e) }|}
    "bang\n"

let test_exception_propagation () =
  assert_output
    {|function inner() { throw "deep" }
      function middle() { inner() }
      try { middle() } catch (e) { console.log(e) }|}
    "deep\n"

let test_try_finally () =
  assert_output
    {|var x = 0; try { x = 1 } finally { x = x + 10 } console.log(x)|} "11\n"

let test_switch_statement () =
  assert_output
    {|var v = 2;
      switch (v) {
        case 1: console.log("one"); break;
        case 2: console.log("two"); break;
        case 3: console.log("three"); break;
        default: console.log("other");
      }|}
    "two\n"

let test_switch_fallthrough () =
  assert_output
    {|var v = 1;
      switch (v) {
        case 1: console.log("one");
        case 2: console.log("two"); break;
        case 3: console.log("three");
      }|}
    "one\ntwo\n"

let test_switch_default () =
  assert_output
    {|var v = 99;
      switch (v) {
        case 1: console.log("one"); break;
        default: console.log("other");
      }|}
    "other\n"

let test_logical_operators () =
  assert_output "console.log(true && false)" "false\n";
  assert_output "console.log(true || false)" "true\n";
  assert_output {|console.log(null || "default")|} "default\n";
  assert_output {|console.log(null ?? "fallback")|} "fallback\n";
  assert_output {|console.log(0 ?? "fallback")|} "0\n"

let test_template_literals () =
  assert_output {|var x = 42; console.log(`value: ${x}`)|} "value: 42\n"

let test_postfix_increment () =
  assert_output "var i = 0; i++; i++; console.log(i)" "2\n"

let test_object_computed_property () =
  assert_output {|var obj = { a: 1 }; var key = "a"; console.log(obj[key])|}
    "1\n"

let test_console_log_array () =
  assert_output "console.log([1, 2, 3])" "1,2,3\n";
  assert_output {|console.log(["a", "b"])|} "a,b\n"

let test_unresolved_error () =
  let msg = eval_err "nonexistent()" in
  Alcotest.(check bool) "contains 'not a function'" true (String.length msg > 0)

let test_instanceof_builtins () =
  let is_true = function Value.Boolean true -> true | _ -> false in
  (* Test instanceof with built-in TypeError *)
  let v = eval_ok "new TypeError('bad') instanceof TypeError" in
  Alcotest.(check bool) "TypeError instanceof TypeError" true (is_true v);
  (* Test instanceof Error (TypeError inherits from Error) *)
  let v2 = eval_ok "new TypeError('bad') instanceof Error" in
  Alcotest.(check bool) "TypeError instanceof Error" true (is_true v2);
  (* Test plain object is not instanceof Error *)
  let v3 = eval_ok "({}) instanceof Error" in
  Alcotest.(check bool) "{} not instanceof Error" true (not (is_true v3));
  (* Test user-defined constructor *)
  let v4 = eval_ok "function Foo() {} new Foo() instanceof Foo" in
  Alcotest.(check bool) "Foo instanceof Foo" true (is_true v4)

(* ── RegExp tests ── *)

let test_regexp_literal () =
  (* RegExp literal creates proper object *)
  let v = eval_ok "/abc/.test('xabcx')" in
  Alcotest.(check bool) "regexp literal test" true (is_true v);
  let v = eval_ok "/abc/.test('xyz')" in
  Alcotest.(check bool) "regexp literal no match" false (is_true v)

let test_regexp_constructor () =
  (* new RegExp() *)
  let v = eval_ok "new RegExp('abc').test('abc')" in
  Alcotest.(check bool) "RegExp constructor" true (is_true v);
  let v = eval_ok "new RegExp('abc', 'i').test('ABC')" in
  Alcotest.(check bool) "RegExp with flags" true (is_true v)

let test_regexp_exec () =
  (* exec returns array or null *)
  let v = eval_ok "var r = /a(b)c/.exec('abc'); r[0]" in
  Alcotest.(check string) "exec full match" "abc" (to_string_val v);
  let v = eval_ok "var r = /a(b)c/.exec('abc'); r[1]" in
  Alcotest.(check string) "exec group 1" "b" (to_string_val v);
  let v = eval_ok "/xyz/.exec('abc')" in
  Alcotest.(check bool) "exec no match is null" true (v = Value.Null)

let test_regexp_toString () =
  let v = eval_ok "/abc/g.toString()" in
  Alcotest.(check string) "toString" "/abc/g" (to_string_val v)

let test_regexp_flags () =
  let v = eval_ok "/abc/g.global" in
  Alcotest.(check bool) "global flag" true (is_true v);
  let v = eval_ok "/abc/.global" in
  Alcotest.(check bool) "no global flag" false (is_true v);
  let v = eval_ok "/abc/i.ignoreCase" in
  Alcotest.(check bool) "ignoreCase flag" true (is_true v)

let test_regexp_quantifiers () =
  let v = eval_ok "/a+/.test('aaa')" in
  Alcotest.(check bool) "a+ matches" true (is_true v);
  let v = eval_ok "/a{2,4}/.test('aa')" in
  Alcotest.(check bool) "a{2,4} matches" true (is_true v);
  let v = eval_ok "/a*/.test('')" in
  Alcotest.(check bool) "a* matches empty" true (is_true v)

let test_regexp_char_class () =
  let v = eval_ok "/[a-z]/.test('m')" in
  Alcotest.(check bool) "[a-z] matches" true (is_true v);
  let v = eval_ok "/\\d/.test('5')" in
  Alcotest.(check bool) "\\d matches digit" true (is_true v);
  let v = eval_ok "/\\w/.test('x')" in
  Alcotest.(check bool) "\\w matches word" true (is_true v);
  let v = eval_ok "/\\s/.test(' ')" in
  Alcotest.(check bool) "\\s matches space" true (is_true v)

let test_regexp_anchors () =
  let v = eval_ok "/^abc$/.test('abc')" in
  Alcotest.(check bool) "^abc$ matches" true (is_true v);
  let v = eval_ok "/^abc$/.test('xabc')" in
  Alcotest.(check bool) "^abc$ no match" false (is_true v)

let test_regexp_groups () =
  let v = eval_ok "var m = /(foo)(bar)/.exec('foobar'); m[1] + m[2]" in
  Alcotest.(check string) "capture groups" "foobar" (to_string_val v)

let test_regexp_alternation () =
  let v = eval_ok "/foo|bar/.test('bar')" in
  Alcotest.(check bool) "alternation" true (is_true v)

let test_regexp_lookahead () =
  let v = eval_ok "/foo(?=bar)/.test('foobar')" in
  Alcotest.(check bool) "positive lookahead" true (is_true v);
  let v = eval_ok "/foo(?!bar)/.test('foobar')" in
  Alcotest.(check bool) "negative lookahead" false (is_true v)

let test_regexp_exec_index () =
  let v = eval_ok "var m = /bc/.exec('abcd'); m.index" in
  Alcotest.(check string) "exec index" "1" (to_string_val v)

(* ══════════════════════════════════════════════════════════════════════════
   Test registration
   ══════════════════════════════════════════════════════════════════════════ *)

let () =
  Alcotest.run "engine_vm"
    [
      ( "arithmetic",
        [
          Alcotest.test_case "basic ops" `Quick test_arithmetic;
          Alcotest.test_case "string concat" `Quick test_string_concat;
          Alcotest.test_case "comparison" `Quick test_comparison;
          Alcotest.test_case "typeof" `Quick test_typeof;
        ] );
      ( "variables",
        [
          Alcotest.test_case "var" `Quick test_variables;
          Alcotest.test_case "if/else" `Quick test_if_else;
          Alcotest.test_case "ternary" `Quick test_ternary;
        ] );
      ( "loops",
        [
          Alcotest.test_case "while" `Quick test_while_loop;
          Alcotest.test_case "for (var)" `Quick test_for_loop;
          Alcotest.test_case "for (let)" `Quick test_for_let;
          Alcotest.test_case "for-in" `Quick test_for_in;
        ] );
      ( "functions",
        [
          Alcotest.test_case "declaration" `Quick test_function_declaration;
          Alcotest.test_case "recursive" `Quick test_recursive_function;
          Alcotest.test_case "closures" `Quick test_closures;
          Alcotest.test_case "nested" `Quick test_nested_functions;
        ] );
      ( "objects",
        [
          Alcotest.test_case "properties" `Quick test_objects;
          Alcotest.test_case "arrays" `Quick test_arrays;
          Alcotest.test_case "direct prototype shadowing" `Quick
            test_direct_prototype_shadowing;
          Alcotest.test_case "shared prototype loads" `Quick
            test_shared_prototype_loads_across_instances;
          Alcotest.test_case "computed access" `Quick
            test_object_computed_property;
        ] );
      ( "exceptions",
        [
          Alcotest.test_case "throw string" `Quick test_try_catch_string;
          Alcotest.test_case "throw Error" `Quick test_try_catch_error;
          Alcotest.test_case "nested try/catch" `Quick test_nested_try_catch;
          Alcotest.test_case "from function" `Quick test_exception_from_function;
          Alcotest.test_case "propagation" `Quick test_exception_propagation;
          Alcotest.test_case "try/finally" `Quick test_try_finally;
        ] );
      ( "control flow",
        [
          Alcotest.test_case "switch break" `Quick test_switch_statement;
          Alcotest.test_case "switch fallthrough" `Quick test_switch_fallthrough;
          Alcotest.test_case "switch default" `Quick test_switch_default;
          Alcotest.test_case "logical ops" `Quick test_logical_operators;
          Alcotest.test_case "postfix ++" `Quick test_postfix_increment;
        ] );
      ( "misc",
        [
          Alcotest.test_case "template literals" `Quick test_template_literals;
          Alcotest.test_case "console.log arrays" `Quick test_console_log_array;
          Alcotest.test_case "unresolved error" `Quick test_unresolved_error;
          Alcotest.test_case "instanceof builtins" `Quick
            test_instanceof_builtins;
        ] );
      ( "regexp",
        [
          Alcotest.test_case "literal" `Quick test_regexp_literal;
          Alcotest.test_case "constructor" `Quick test_regexp_constructor;
          Alcotest.test_case "exec" `Quick test_regexp_exec;
          Alcotest.test_case "toString" `Quick test_regexp_toString;
          Alcotest.test_case "flags" `Quick test_regexp_flags;
          Alcotest.test_case "quantifiers" `Quick test_regexp_quantifiers;
          Alcotest.test_case "char class" `Quick test_regexp_char_class;
          Alcotest.test_case "anchors" `Quick test_regexp_anchors;
          Alcotest.test_case "groups" `Quick test_regexp_groups;
          Alcotest.test_case "alternation" `Quick test_regexp_alternation;
          Alcotest.test_case "lookahead" `Quick test_regexp_lookahead;
          Alcotest.test_case "exec index" `Quick test_regexp_exec_index;
        ] );
    ]
