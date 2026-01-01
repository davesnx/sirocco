let test title fn = Alcotest.test_case title `Quick fn

let assert_string left right =
  Alcotest.check Alcotest.string "should be equal" right left

let assert_float ?(eps = 0.001) left right =
  Alcotest.check (Alcotest.float eps) "should be equal" right left

let assert_bool left right =
  Alcotest.check Alcotest.bool "should be equal" right left

let assert_true value = Alcotest.check Alcotest.bool "should be true" true value

let assert_false value =
  Alcotest.check Alcotest.bool "should be false" false value

let ctx = JSC.Context.create ()

let test_basic_eval () =
  let result = JSC.eval_exn ctx "1 + 2" in
  let num = JSC.Value.to_number ctx result in
  assert_float num 3.0

let test_string_concat () =
  let result = JSC.eval_exn ctx "'Hello' + ' ' + 'World'" in
  let str = JSC.Value.to_string ctx result in
  assert_string str "Hello World"

let test_boolean_logic () =
  let result = JSC.eval_exn ctx "true && false" in
  let b = JSC.Value.to_bool ctx result in
  assert_bool b false

let test_undefined_type () =
  let undefined = JSC.eval_exn ctx "undefined" in
  assert_true (JSC.Value.is_undefined ctx undefined)

let test_null_type () =
  let null_val = JSC.eval_exn ctx "null" in
  assert_true (JSC.Value.is_null ctx null_val)

let test_number_type () =
  let number = JSC.eval_exn ctx "42" in
  assert_true (JSC.Value.is_number ctx number)

let test_string_type () =
  let string = JSC.eval_exn ctx "'test'" in
  assert_true (JSC.Value.is_string ctx string)

let test_object_type () =
  let obj = JSC.eval_exn ctx "({a: 1})" in
  assert_true (JSC.Value.is_object ctx obj)

let test_make_number () =
  let my_num = JSC.Value.make_number ctx 123.456 in
  assert_float (JSC.Value.to_number ctx my_num) 123.456

let test_make_string () =
  let my_str = JSC.Value.make_string ctx "Created from OCaml" in
  assert_string (JSC.Value.to_string ctx my_str) "Created from OCaml"

let test_object_properties () =
  let obj = JSC.Object.make ctx in
  JSC.Object.set_property ctx obj "foo" (JSC.Value.make_number ctx 42.0);
  JSC.Object.set_property ctx obj "bar" (JSC.Value.make_string ctx "hello");
  let foo_val = JSC.Object.get_property ctx obj "foo" in
  let bar_val = JSC.Object.get_property ctx obj "bar" in
  assert_float (JSC.Value.to_number ctx foo_val) 42.0;
  assert_string (JSC.Value.to_string ctx bar_val) "hello";
  assert_true (JSC.Object.has_property ctx obj "foo");
  assert_false (JSC.Object.has_property ctx obj "baz")

let test_array () =
  let arr =
    JSC.Object.make_array ctx
      [|
        JSC.Value.make_number ctx 1.0;
        JSC.Value.make_number ctx 2.0;
        JSC.Value.make_number ctx 3.0;
      |]
  in
  assert_true (JSC.Object.is_array ctx arr);
  let elem = JSC.Object.get_property_at_index ctx arr 1 in
  assert_float (JSC.Value.to_number ctx elem) 2.0

let test_callback () =
  let add_callback _ctx args =
    if Array.length args >= 2 then
      let a = JSC.Value.to_number _ctx args.(0) in
      let b = JSC.Value.to_number _ctx args.(1) in
      JSC.Value.make_number _ctx (a +. b)
    else JSC.Value.make_undefined _ctx
  in
  let add_fn =
    JSC.Object.make_function_with_callback ctx (Some "add") add_callback
  in
  assert_true (JSC.Object.is_function ctx add_fn);
  let global = JSC.Context.global_object ctx in
  JSC.Object.set_property ctx global "add" add_fn;
  let result = JSC.eval_exn ctx "add(10, 32)" in
  assert_float (JSC.Value.to_number ctx result) 42.0

let eval_tests =
  [
    test "basic arithmetic" test_basic_eval;
    test "string concatenation" test_string_concat;
    test "boolean logic" test_boolean_logic;
  ]

let type_tests =
  [
    test "undefined" test_undefined_type;
    test "null" test_null_type;
    test "number" test_number_type;
    test "string" test_string_type;
    test "object" test_object_type;
  ]

let value_tests =
  [ test "make_number" test_make_number; test "make_string" test_make_string ]

let object_tests =
  [ test "properties" test_object_properties; test "array" test_array ]

let callback_tests = [ test "OCaml callback" test_callback ]

let () =
  Alcotest.run "jsc"
    [
      ("eval", eval_tests);
      ("types", type_tests);
      ("values", value_tests);
      ("objects", object_tests);
      ("callbacks", callback_tests);
    ];
  JSC.Context.release ctx
