[@@@ocaml.warning "-32-33"]

(** End-to-end builtin tests: parse → analyze → compile → execute. Tests all
    built-in objects and methods registered by the builtins library. *)

open Engine_value

(* ══════════════════════════════════════════════════════════════════════════
   Test helpers
   ══════════════════════════════════════════════════════════════════════════ *)

(** Evaluate a JS source string and return the result value or error string. *)
let eval source =
  let ctx = Engine_vm.Vm.create_context () in
  Engine_vm.Vm.eval_source ctx source

let eval_ok source =
  match eval source with
  | Ok v -> v
  | Error msg -> Alcotest.fail (Printf.sprintf "Expected Ok, got Error: %s" msg)

let eval_err source =
  match eval source with
  | Ok _ -> Alcotest.fail "Expected Error, got Ok"
  | Error msg -> msg

(** Assert eval result equals expected boolean. *)
let assert_true msg source =
  let v = eval_ok source in
  Alcotest.(check bool)
    msg true
    (match v with Value.Boolean true -> true | _ -> false)

let assert_false msg source =
  let v = eval_ok source in
  Alcotest.(check bool)
    msg true
    (match v with Value.Boolean false -> true | _ -> false)

(** Assert eval result equals expected number. *)
let assert_num msg expected source =
  let v = eval_ok source in
  let actual =
    match v with
    | Value.Int i -> Float.of_int i
    | Value.Float f -> f
    | _ -> Alcotest.fail (Printf.sprintf "%s: not a number" msg)
  in
  Alcotest.(check (float 0.0001)) msg expected actual

(** Assert eval result equals expected string. *)
let assert_str msg expected source =
  let v = eval_ok source in
  match v with
  | Value.String s ->
      Alcotest.(check string) msg expected (Js_string.to_string s)
  | _ ->
      Alcotest.fail
        (Printf.sprintf "%s: not a string, got %s" msg (Value.typeof_string v))

(** Assert eval result is undefined. *)
let assert_undef msg source =
  let v = eval_ok source in
  Alcotest.(check bool)
    msg true
    (match v with Value.Undefined -> true | _ -> false)

(** Assert eval result is null. *)
let assert_null msg source =
  let v = eval_ok source in
  Alcotest.(check bool)
    msg true
    (match v with Value.Null -> true | _ -> false)

(** Set up a context with console.log capturing output. *)
let eval_with_output source =
  let output = Buffer.create 256 in
  let ctx = Engine_vm.Vm.create_context () in
  let console_obj = Js_object.create () in
  Engine_vm.Vm.register_on_object ctx console_obj "log"
    (fun _ctx ~this:_ ~args ->
      let parts =
        Array.to_list args
        |> List.map (fun (v : Value.t) ->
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
                     if float_of_int i = f then string_of_int i
                     else Printf.sprintf "%g" f
               | String s -> Js_string.to_string s
               | Symbol _ -> "Symbol()"
               | BigInt z -> Z.to_string z
               | Object _ -> "[object Object]")
      in
      Buffer.add_string output (String.concat " " parts);
      Buffer.add_char output '\n';
      Ok Value.Undefined);
  Js_object.set_property
    (Engine_vm.Vm.global_object ctx)
    "console" (Value.Object console_obj);
  let result = Engine_vm.Vm.eval_source ctx source in
  (result, Buffer.contents output)

let assert_output source expected =
  let _result, output = eval_with_output source in
  Alcotest.(check string) "output" expected output

(* ══════════════════════════════════════════════════════════════════════════
   Math tests
   ══════════════════════════════════════════════════════════════════════════ *)

let test_math_constants () =
  assert_num "Math.PI" 3.14159265358979 "Math.PI";
  assert_num "Math.E" 2.71828182845905 "Math.E";
  assert_num "Math.LN2" 0.693147180559945 "Math.LN2";
  assert_num "Math.LN10" 2.30258509299405 "Math.LN10";
  assert_num "Math.LOG2E" 1.44269504088896 "Math.LOG2E";
  assert_num "Math.LOG10E" 0.434294481903252 "Math.LOG10E";
  assert_num "Math.SQRT2" 1.41421356237310 "Math.SQRT2";
  assert_num "Math.SQRT1_2" 0.707106781186548 "Math.SQRT1_2"

let test_math_basic () =
  assert_num "Math.abs(-5)" 5.0 "Math.abs(-5)";
  assert_num "Math.abs(3)" 3.0 "Math.abs(3)";
  assert_num "Math.ceil(1.1)" 2.0 "Math.ceil(1.1)";
  assert_num "Math.ceil(-1.1)" (-1.0) "Math.ceil(-1.1)";
  assert_num "Math.floor(1.9)" 1.0 "Math.floor(1.9)";
  assert_num "Math.floor(-1.1)" (-2.0) "Math.floor(-1.1)";
  assert_num "Math.round(1.5)" 2.0 "Math.round(1.5)";
  assert_num "Math.round(1.4)" 1.0 "Math.round(1.4)";
  assert_num "Math.trunc(1.9)" 1.0 "Math.trunc(1.9)";
  assert_num "Math.trunc(-1.9)" (-1.0) "Math.trunc(-1.9)";
  assert_num "Math.sqrt(9)" 3.0 "Math.sqrt(9)";
  assert_num "Math.pow(2, 10)" 1024.0 "Math.pow(2, 10)";
  assert_num "Math.max(1, 2, 3)" 3.0 "Math.max(1, 2, 3)";
  assert_num "Math.min(1, 2, 3)" 1.0 "Math.min(1, 2, 3)";
  assert_num "Math.sign(-5)" (-1.0) "Math.sign(-5)";
  assert_num "Math.sign(5)" 1.0 "Math.sign(5)";
  assert_num "Math.sign(0)" 0.0 "Math.sign(0)";
  assert_num "Math.log(1)" 0.0 "Math.log(1)";
  assert_num "Math.exp(0)" 1.0 "Math.exp(0)";
  assert_num "Math.clz32(1)" 31.0 "Math.clz32(1)"

let test_math_trig () =
  assert_num "Math.sin(0)" 0.0 "Math.sin(0)";
  assert_num "Math.cos(0)" 1.0 "Math.cos(0)";
  assert_num "Math.tan(0)" 0.0 "Math.tan(0)";
  assert_num "Math.atan2(1, 1)" 0.785398163397448 "Math.atan2(1, 1)"

(* ══════════════════════════════════════════════════════════════════════════
   Object tests
   ══════════════════════════════════════════════════════════════════════════ *)

let test_object_keys () =
  assert_str "Object.keys" "a,b"
    {|var o = {a: 1, b: 2, c: 3}; Object.keys(o).slice(0, 2).join(",")|};
  assert_num "Object.keys length" 3.0 "Object.keys({a: 1, b: 2, c: 3}).length"

let test_object_values () =
  assert_num "Object.values" 6.0
    {|var vs = Object.values({a: 1, b: 2, c: 3}); vs[0] + vs[1] + vs[2]|}

let test_object_entries () =
  assert_num "Object.entries length" 2.0
    {|Object.entries({x: 10, y: 20}).length|}

let test_object_assign () =
  assert_num "Object.assign" 42.0 {|var t = {}; Object.assign(t, {a: 42}); t.a|}

let test_object_create () =
  assert_true "Object.create"
    {|
    var proto = {greet: function() { return 42; }};
    var obj = Object.create(proto);
    obj.greet() === 42
  |}

let test_object_freeze () =
  assert_true "Object.isFrozen"
    {|
    var o = {x: 1};
    Object.freeze(o);
    Object.isFrozen(o)
  |}

let test_object_define_property () =
  assert_num "Object.defineProperty" 99.0
    {|var o = {}; Object.defineProperty(o, "x", {value: 99, writable: false}); o.x|}

let test_object_get_prototype_of () =
  assert_true "Object.getPrototypeOf"
    {|
    function Foo() {}
    var f = new Foo();
    Object.getPrototypeOf(f) === Foo.prototype
  |}

let test_object_set_prototype_of () =
  assert_num "Object.setPrototypeOf invalidates cached proto hit" 9.0
    {|
    var proto1 = { value: 1 };
    var proto2 = { value: 9 };
    var obj = Object.create(proto1);
    var sink = 0;
    for (var i = 0; i < 200; i++) {
      sink = obj.value;
    }
    Object.setPrototypeOf(obj, proto2);
    obj.value
  |}

let test_object_define_property_on_prototype () =
  assert_num "Object.defineProperty invalidates shared proto hit" 18.0
    {|
    var proto = { value: 4 };
    var a = Object.create(proto);
    var b = Object.create(proto);
    function getValue(obj) {
      return obj.value;
    }
    var sink = 0;
    for (var i = 0; i < 200; i++) {
      sink += getValue(i % 2 === 0 ? a : b);
    }
    Object.defineProperty(proto, "value", { value: 9, writable: true, configurable: true });
    getValue(a) + getValue(b)
  |}

let test_object_is () =
  assert_true "Object.is NaN" "Object.is(NaN, NaN)";
  assert_false "Object.is 0 -0" "Object.is(0, -0)";
  assert_true "Object.is same" "Object.is(42, 42)"

let test_object_has_own () =
  assert_true "Object.hasOwn" {|Object.hasOwn({x: 1}, "x")|};
  assert_false "Object.hasOwn missing" {|Object.hasOwn({x: 1}, "y")|}

(* ══════════════════════════════════════════════════════════════════════════
   Array tests
   ══════════════════════════════════════════════════════════════════════════ *)

let test_array_isarray () =
  assert_true "Array.isArray([])" "Array.isArray([])";
  assert_true "Array.isArray([1,2])" "Array.isArray([1, 2])";
  assert_false "Array.isArray({})" "Array.isArray({})";
  assert_false "Array.isArray(42)" "Array.isArray(42)"

let test_array_push_pop () =
  assert_num "push" 3.0 "var a = [1]; a.push(2, 3); a.length";
  assert_num "pop" 3.0 "var a = [1, 2, 3]; a.pop()"

let test_array_shift_unshift () =
  assert_num "shift" 1.0 "var a = [1, 2, 3]; a.shift()";
  assert_num "unshift" 4.0 "var a = [2, 3]; a.unshift(0, 1); a.length"

let test_array_join () =
  assert_str "join" "1-2-3" "[1, 2, 3].join('-')";
  assert_str "join default" "1,2,3" "[1, 2, 3].join()"

let test_array_indexof () =
  assert_num "indexOf found" 1.0 "[10, 20, 30].indexOf(20)";
  assert_num "indexOf not found" (-1.0) "[10, 20, 30].indexOf(99)";
  assert_num "lastIndexOf" 3.0 "[1, 2, 3, 2].lastIndexOf(2)"

let test_array_includes () =
  assert_true "includes found" "[1, 2, 3].includes(2)";
  assert_false "includes not found" "[1, 2, 3].includes(99)"

let test_array_slice () =
  assert_num "slice length" 2.0 "[1, 2, 3, 4].slice(1, 3).length";
  assert_num "slice[0]" 2.0 "[1, 2, 3, 4].slice(1, 3)[0]"

let test_array_concat () =
  assert_num "concat length" 4.0 "[1, 2].concat([3, 4]).length"

let test_array_map () =
  assert_num "map" 4.0
    "var r = [1, 2, 3].map(function(x) { return x * 2; }); r[1]"

let test_array_filter () =
  assert_num "filter" 2.0
    "[1, 2, 3, 4].filter(function(x) { return x > 2; }).length"

let test_array_reduce () =
  assert_num "reduce" 10.0
    "[1, 2, 3, 4].reduce(function(a, b) { return a + b; }, 0)"

let test_array_find () =
  assert_num "find" 3.0 "[1, 2, 3, 4].find(function(x) { return x > 2; })";
  assert_num "findIndex" 2.0
    "[1, 2, 3, 4].findIndex(function(x) { return x > 2; })"

let test_array_some_every () =
  assert_true "some" "[1, 2, 3].some(function(x) { return x > 2; })";
  assert_false "every" "[1, 2, 3].every(function(x) { return x > 2; })";
  assert_true "every all" "[4, 5, 6].every(function(x) { return x > 2; })"

let test_array_reverse () =
  assert_num "reverse" 3.0 "var a = [1, 2, 3]; a.reverse(); a[0]"

let test_array_sort () =
  assert_num "sort" 1.0
    "var a = [3, 1, 2]; a.sort(function(a, b) { return a - b; }); a[0]"

let test_array_splice () =
  assert_num "splice" 3.0 "var a = [1, 2, 3, 4, 5]; a.splice(1, 2); a.length";
  assert_num "splice first" 1.0 "var a = [1, 2, 3, 4, 5]; a.splice(1, 2); a[0]";
  assert_num "splice second" 4.0 "var a = [1, 2, 3, 4, 5]; a.splice(1, 2); a[1]"

let test_array_flat () = assert_num "flat" 4.0 "[1, [2, 3], 4].flat().length"

let test_array_fill () =
  assert_num "fill" 0.0 "var a = [1, 2, 3]; a.fill(0); a[1]"

let test_array_at () =
  assert_num "at" 3.0 "[1, 2, 3].at(-1)";
  assert_num "at positive" 1.0 "[1, 2, 3].at(0)"

let test_array_foreach () =
  assert_num "forEach" 6.0
    {|var sum = 0; [1, 2, 3].forEach(function(x) { sum = sum + x; }); sum|}

(* ══════════════════════════════════════════════════════════════════════════
   String tests
   ══════════════════════════════════════════════════════════════════════════ *)

let test_string_charat () =
  assert_str "charAt" "e" {|"hello".charAt(1)|};
  assert_num "charCodeAt" 104.0 {|"hello".charCodeAt(0)|}

let test_string_indexof () =
  assert_num "indexOf" 2.0 {|"hello".indexOf("llo")|};
  assert_num "indexOf not found" (-1.0) {|"hello".indexOf("xyz")|};
  assert_num "lastIndexOf" 7.0 {|"hello, hello".lastIndexOf("hello")|}

let test_string_includes () =
  assert_true "includes" {|"hello world".includes("world")|};
  assert_false "includes missing" {|"hello world".includes("xyz")|}

let test_string_starts_ends () =
  assert_true "startsWith" {|"hello".startsWith("hel")|};
  assert_false "startsWith false" {|"hello".startsWith("ell")|};
  assert_true "endsWith" {|"hello".endsWith("llo")|};
  assert_false "endsWith false" {|"hello".endsWith("hel")|}

let test_string_slice () =
  assert_str "slice" "ell" {|"hello".slice(1, 4)|};
  assert_str "slice negative" "lo" {|"hello".slice(-2)|}

let test_string_substring () =
  assert_str "substring" "ell" {|"hello".substring(1, 4)|}

let test_string_case () =
  assert_str "toLowerCase" "hello" {|"HELLO".toLowerCase()|};
  assert_str "toUpperCase" "HELLO" {|"hello".toUpperCase()|};
  (* Unicode case mapping: sharp-s -> SS *)
  assert_str "sharp-s toUpperCase" "SS" {|"\u00DF".toUpperCase()|};
  (* toLocaleLowerCase / toLocaleUpperCase (delegates to Unicode) *)
  assert_str "toLocaleLowerCase" "hello" {|"HELLO".toLocaleLowerCase()|};
  assert_str "toLocaleUpperCase" "HELLO" {|"hello".toLocaleUpperCase()|}

let test_string_normalize () =
  (* Default is NFC *)
  assert_str "normalize default" "\xC3\xA9" {|"e\u0301".normalize()|};
  assert_str "normalize NFC" "\xC3\xA9" {|"e\u0301".normalize("NFC")|};
  (* NFKC: fi ligature -> fi *)
  assert_str "normalize NFKC" "fi" {|"\uFB01".normalize("NFKC")|};
  (* Invalid form throws RangeError — just check we get an error *)
  let _err = eval_err {|"hello".normalize("BOGUS")|} in
  ()

let test_string_locale_compare () =
  assert_num "localeCompare equal" 0.0 {|"abc".localeCompare("abc")|};
  assert_num "localeCompare less" (-1.0) {|"abc".localeCompare("def")|};
  assert_num "localeCompare greater" 1.0 {|"def".localeCompare("abc")|}

let test_string_trim () =
  assert_str "trim" "hello" {|"  hello  ".trim()|};
  assert_str "trimStart" "hello  " {|"  hello  ".trimStart()|};
  assert_str "trimEnd" "  hello" {|"  hello  ".trimEnd()|}

let test_string_split () =
  assert_num "split length" 3.0 {|"a,b,c".split(",").length|};
  assert_str "split[1]" "b" {|"a,b,c".split(",")[1]|}

let test_string_repeat () = assert_str "repeat" "abcabc" {|"abc".repeat(2)|}

let test_string_pad () =
  assert_str "padStart" "  hi" {|"hi".padStart(4)|};
  assert_str "padStart char" "00hi" {|"hi".padStart(4, "0")|};
  assert_str "padEnd" "hi  " {|"hi".padEnd(4)|};
  assert_str "padEnd char" "hi00" {|"hi".padEnd(4, "0")|}

let test_string_replace () =
  assert_str "replace" "hXllo" {|"hello".replace("e", "X")|};
  assert_str "replaceAll" "heXXo" {|"hello".replaceAll("l", "X")|}

let test_string_at () =
  assert_str "at" "o" {|"hello".at(-1)|};
  assert_str "at positive" "h" {|"hello".at(0)|}

let test_string_length () = assert_num "length" 5.0 {|"hello".length|}

(* ══════════════════════════════════════════════════════════════════════════
   Number tests
   ══════════════════════════════════════════════════════════════════════════ *)

let test_number_constructor () =
  assert_num "Number('42')" 42.0 {|Number("42")|};
  assert_num "Number(true)" 1.0 "Number(true)";
  assert_num "Number(false)" 0.0 "Number(false)"

let test_number_static_props () =
  assert_true "Number.isFinite" "Number.isFinite(42)";
  assert_false "Number.isFinite Infinity" "Number.isFinite(Infinity)";
  assert_true "Number.isInteger" "Number.isInteger(42)";
  assert_false "Number.isInteger float" "Number.isInteger(42.5)";
  assert_true "Number.isNaN" "Number.isNaN(NaN)";
  assert_false "Number.isNaN 42" "Number.isNaN(42)";
  assert_true "Number.isSafeInteger" "Number.isSafeInteger(42)"

let test_number_parse () =
  assert_num "Number.parseInt" 42.0 {|Number.parseInt("42")|};
  assert_num "Number.parseFloat" 3.14 {|Number.parseFloat("3.14")|}

let test_number_prototype () =
  assert_str "toFixed" "3.14" "(3.14159).toFixed(2)";
  assert_str "toString" "42" "(42).toString()";
  assert_str "toString base16" "ff" "(255).toString(16)"

(* ══════════════════════════════════════════════════════════════════════════
   Boolean tests
   ══════════════════════════════════════════════════════════════════════════ *)

let test_boolean_constructor () =
  assert_true "Boolean(1)" "Boolean(1) === true";
  assert_true "Boolean('')" "Boolean('') === false";
  assert_true "Boolean(null)" "Boolean(null) === false";
  assert_true "Boolean(undefined)" "Boolean(undefined) === false";
  assert_true "Boolean('hello')" {|Boolean("hello") === true|}

(* ══════════════════════════════════════════════════════════════════════════
   Error tests
   ══════════════════════════════════════════════════════════════════════════ *)

let test_error_constructor () =
  assert_str "Error name" "Error" {|var e = new Error("test"); e.name|};
  assert_str "Error message" "test" {|var e = new Error("test"); e.message|}

let test_error_types () =
  assert_str "TypeError" "TypeError" {|var e = new TypeError("bad"); e.name|};
  assert_str "RangeError" "RangeError" {|var e = new RangeError("bad"); e.name|}

let test_error_instanceof () =
  assert_true "TypeError instanceof TypeError"
    "new TypeError('bad') instanceof TypeError";
  assert_true "TypeError instanceof Error"
    "new TypeError('bad') instanceof Error";
  assert_false "{} not instanceof Error" "({}) instanceof Error"

let test_error_prototype_tostring () =
  assert_str "Error.prototype.toString" "TypeError: bad"
    {|var e = new TypeError("bad"); e.toString()|}

(* ══════════════════════════════════════════════════════════════════════════
   Function tests
   ══════════════════════════════════════════════════════════════════════════ *)

let test_function_call () =
  assert_num "Function.prototype.call" 42.0
    {|function f() { return this.x; }
      var obj = {x: 42};
      f.call(obj)|}

let test_function_apply () =
  assert_num "Function.prototype.apply" 6.0
    {|function add(a, b, c) { return a + b + c; }
      add.apply(null, [1, 2, 3])|}

let test_function_bind () =
  assert_num "Function.prototype.bind" 42.0
    {|function f() { return this.x; }
      var bound = f.bind({x: 42});
      bound()|}

(* ══════════════════════════════════════════════════════════════════════════
   JSON tests
   ══════════════════════════════════════════════════════════════════════════ *)

let test_json_parse () =
  assert_num "JSON.parse number" 42.0 {|JSON.parse("42")|};
  assert_str "JSON.parse string" "hello" {|JSON.parse('"hello"')|};
  assert_true "JSON.parse true" {|JSON.parse("true") === true|};
  assert_null "JSON.parse null" {|JSON.parse("null")|};
  assert_num "JSON.parse object" 42.0 {|var o = JSON.parse('{"x": 42}'); o.x|};
  assert_num "JSON.parse array" 3.0
    {|var a = JSON.parse("[1, 2, 3]"); a.length|}

let test_json_stringify () =
  assert_str "JSON.stringify number" "42" "JSON.stringify(42)";
  assert_str "JSON.stringify string" {|"hello"|} {|JSON.stringify("hello")|};
  assert_str "JSON.stringify bool" "true" "JSON.stringify(true)";
  assert_str "JSON.stringify null" "null" "JSON.stringify(null)"

(* ══════════════════════════════════════════════════════════════════════════
   Global functions tests
   ══════════════════════════════════════════════════════════════════════════ *)

let test_global_parseint () =
  assert_num "parseInt" 42.0 {|parseInt("42")|};
  assert_num "parseInt hex" 255.0 {|parseInt("ff", 16)|};
  assert_num "parseInt leading" 42.0 {|parseInt("42abc")|}

let test_global_parsefloat () =
  assert_num "parseFloat" 3.14 {|parseFloat("3.14")|};
  assert_num "parseFloat int" 42.0 {|parseFloat("42")|}

let test_global_isnan () =
  assert_true "isNaN(NaN)" "isNaN(NaN)";
  assert_false "isNaN(42)" "isNaN(42)"

let test_global_isfinite () =
  assert_true "isFinite(42)" "isFinite(42)";
  assert_false "isFinite(Infinity)" "isFinite(Infinity)";
  assert_false "isFinite(NaN)" "isFinite(NaN)"

let test_global_constants () =
  assert_true "undefined" "undefined === undefined";
  assert_true "NaN" "isNaN(NaN)";
  assert_true "Infinity" "Infinity > 999999999"

(* ══════════════════════════════════════════════════════════════════════════
   Prototype chain tests
   ══════════════════════════════════════════════════════════════════════════ *)

let test_prototype_chain () =
  (* User constructors *)
  assert_true "user instanceof" "function A() {} new A() instanceof A";
  (* Method inheritance *)
  assert_true "Object.prototype.hasOwnProperty"
    {|var o = {x: 1}; o.hasOwnProperty("x")|};
  (* toString *)
  assert_str "Object.prototype.toString" "[object Object]"
    {|var o = {}; o.toString()|}

let test_primitive_autobox () =
  (* String primitive auto-boxing *)
  assert_num "string length" 5.0 {|"hello".length|};
  assert_str "string charAt" "e" {|"hello".charAt(1)|};
  (* Number prototype methods *)
  assert_str "number toFixed" "3.14" "(3.14159).toFixed(2)"

let test_accessor_properties () =
  (* Getter via Object.defineProperty *)
  assert_num "getter" 42.0
    {|
    var obj = {};
    Object.defineProperty(obj, "x", {
      get: function() { return 42; },
      configurable: true
    });
    obj.x
  |};
  (* Getter + Setter *)
  assert_num "getter+setter" 84.0
    {|
    var obj = {_val: 42};
    Object.defineProperty(obj, "doubled", {
      get: function() { return this._val * 2; },
      configurable: true
    });
    obj.doubled
  |};
  (* Setter modifies internal state *)
  assert_num "setter" 100.0
    {|
    var obj = {_val: 0};
    Object.defineProperty(obj, "val", {
      get: function() { return this._val; },
      set: function(v) { this._val = v; },
      configurable: true
    });
    obj.val = 100;
    obj.val
  |}

(* ══════════════════════════════════════════════════════════════════════════
   Object.prototype methods tests
   ══════════════════════════════════════════════════════════════════════════ *)

let test_object_prototype_methods () =
  assert_true "hasOwnProperty true" {|var o = {x: 1}; o.hasOwnProperty("x")|};
  assert_false "hasOwnProperty false" {|var o = {x: 1}; o.hasOwnProperty("y")|};
  assert_true "propertyIsEnumerable"
    {|var o = {x: 1}; o.propertyIsEnumerable("x")|}

(* ══════════════════════════════════════════════════════════════════════════
   String constructor tests
   ══════════════════════════════════════════════════════════════════════════ *)

let test_string_constructor () =
  assert_str "String(42)" "42" {|String(42)|};
  assert_str "String(true)" "true" {|String(true)|};
  assert_str "String(null)" "null" {|String(null)|};
  assert_str "String(undefined)" "undefined" {|String(undefined)|}

let test_string_fromcharcode () =
  assert_str "fromCharCode" "ABC" "String.fromCharCode(65, 66, 67)"

(* ══════════════════════════════════════════════════════════════════════════
   Array.from / Array.of tests
   ══════════════════════════════════════════════════════════════════════════ *)

let test_array_of () =
  assert_num "Array.of length" 3.0 "Array.of(1, 2, 3).length";
  assert_num "Array.of[1]" 2.0 "Array.of(1, 2, 3)[1]"

(* ══════════════════════════════════════════════════════════════════════════
   Intl stub tests
   ══════════════════════════════════════════════════════════════════════════ *)

let test_intl_exists () =
  assert_str "typeof Intl" "object" {|typeof Intl|};
  assert_true "Intl is truthy" {|typeof Intl !== "undefined"|}

let test_intl_constructors_exist () =
  assert_str "typeof Intl.Collator" "function" {|typeof Intl.Collator|};
  assert_str "typeof Intl.NumberFormat" "function" {|typeof Intl.NumberFormat|};
  assert_str "typeof Intl.DateTimeFormat" "function"
    {|typeof Intl.DateTimeFormat|};
  assert_str "typeof Intl.PluralRules" "function" {|typeof Intl.PluralRules|};
  assert_str "typeof Intl.ListFormat" "function" {|typeof Intl.ListFormat|};
  assert_str "typeof Intl.Segmenter" "function" {|typeof Intl.Segmenter|};
  assert_str "typeof Intl.Locale" "function" {|typeof Intl.Locale|};
  assert_str "typeof Intl.DisplayNames" "function" {|typeof Intl.DisplayNames|};
  assert_str "typeof Intl.RelativeTimeFormat" "function"
    {|typeof Intl.RelativeTimeFormat|}

let test_intl_get_canonical_locales () =
  assert_str "typeof getCanonicalLocales" "function"
    {|typeof Intl.getCanonicalLocales|};
  assert_str "typeof supportedValuesOf" "function"
    {|typeof Intl.supportedValuesOf|}

(* ══════════════════════════════════════════════════════════════════════════
   Test registration
   ══════════════════════════════════════════════════════════════════════════ *)

let () =
  Alcotest.run "builtins"
    [
      ( "Math",
        [
          Alcotest.test_case "constants" `Quick test_math_constants;
          Alcotest.test_case "basic" `Quick test_math_basic;
          Alcotest.test_case "trig" `Quick test_math_trig;
        ] );
      ( "Object",
        [
          Alcotest.test_case "keys" `Quick test_object_keys;
          Alcotest.test_case "values" `Quick test_object_values;
          Alcotest.test_case "entries" `Quick test_object_entries;
          Alcotest.test_case "assign" `Quick test_object_assign;
          Alcotest.test_case "create" `Quick test_object_create;
          Alcotest.test_case "freeze" `Quick test_object_freeze;
          Alcotest.test_case "defineProperty" `Quick test_object_define_property;
          Alcotest.test_case "defineProperty shared proto invalidation" `Quick
            test_object_define_property_on_prototype;
          Alcotest.test_case "getPrototypeOf" `Quick
            test_object_get_prototype_of;
          Alcotest.test_case "setPrototypeOf" `Quick
            test_object_set_prototype_of;
          Alcotest.test_case "is" `Quick test_object_is;
          Alcotest.test_case "hasOwn" `Quick test_object_has_own;
        ] );
      ( "Object.prototype",
        [ Alcotest.test_case "methods" `Quick test_object_prototype_methods ] );
      ( "Array",
        [
          Alcotest.test_case "isArray" `Quick test_array_isarray;
          Alcotest.test_case "of" `Quick test_array_of;
          Alcotest.test_case "push/pop" `Quick test_array_push_pop;
          Alcotest.test_case "shift/unshift" `Quick test_array_shift_unshift;
          Alcotest.test_case "join" `Quick test_array_join;
          Alcotest.test_case "indexOf" `Quick test_array_indexof;
          Alcotest.test_case "includes" `Quick test_array_includes;
          Alcotest.test_case "slice" `Quick test_array_slice;
          Alcotest.test_case "concat" `Quick test_array_concat;
          Alcotest.test_case "forEach" `Quick test_array_foreach;
          Alcotest.test_case "map" `Quick test_array_map;
          Alcotest.test_case "filter" `Quick test_array_filter;
          Alcotest.test_case "reduce" `Quick test_array_reduce;
          Alcotest.test_case "find" `Quick test_array_find;
          Alcotest.test_case "some/every" `Quick test_array_some_every;
          Alcotest.test_case "reverse" `Quick test_array_reverse;
          Alcotest.test_case "sort" `Quick test_array_sort;
          Alcotest.test_case "splice" `Quick test_array_splice;
          Alcotest.test_case "flat" `Quick test_array_flat;
          Alcotest.test_case "fill" `Quick test_array_fill;
          Alcotest.test_case "at" `Quick test_array_at;
        ] );
      ( "String",
        [
          Alcotest.test_case "constructor" `Quick test_string_constructor;
          Alcotest.test_case "fromCharCode" `Quick test_string_fromcharcode;
          Alcotest.test_case "charAt/charCodeAt" `Quick test_string_charat;
          Alcotest.test_case "indexOf" `Quick test_string_indexof;
          Alcotest.test_case "includes" `Quick test_string_includes;
          Alcotest.test_case "startsWith/endsWith" `Quick
            test_string_starts_ends;
          Alcotest.test_case "slice" `Quick test_string_slice;
          Alcotest.test_case "substring" `Quick test_string_substring;
          Alcotest.test_case "case" `Quick test_string_case;
          Alcotest.test_case "trim" `Quick test_string_trim;
          Alcotest.test_case "split" `Quick test_string_split;
          Alcotest.test_case "repeat" `Quick test_string_repeat;
          Alcotest.test_case "pad" `Quick test_string_pad;
          Alcotest.test_case "replace" `Quick test_string_replace;
          Alcotest.test_case "at" `Quick test_string_at;
          Alcotest.test_case "length" `Quick test_string_length;
        ] );
      ( "Number",
        [
          Alcotest.test_case "constructor" `Quick test_number_constructor;
          Alcotest.test_case "static props" `Quick test_number_static_props;
          Alcotest.test_case "parse" `Quick test_number_parse;
          Alcotest.test_case "prototype" `Quick test_number_prototype;
        ] );
      ( "Boolean",
        [ Alcotest.test_case "constructor" `Quick test_boolean_constructor ] );
      ( "Error",
        [
          Alcotest.test_case "constructor" `Quick test_error_constructor;
          Alcotest.test_case "types" `Quick test_error_types;
          Alcotest.test_case "instanceof" `Quick test_error_instanceof;
          Alcotest.test_case "toString" `Quick test_error_prototype_tostring;
        ] );
      ( "Function",
        [
          Alcotest.test_case "call" `Quick test_function_call;
          Alcotest.test_case "apply" `Quick test_function_apply;
          Alcotest.test_case "bind" `Quick test_function_bind;
        ] );
      ( "JSON",
        [
          Alcotest.test_case "parse" `Quick test_json_parse;
          Alcotest.test_case "stringify" `Quick test_json_stringify;
        ] );
      ( "globals",
        [
          Alcotest.test_case "parseInt" `Quick test_global_parseint;
          Alcotest.test_case "parseFloat" `Quick test_global_parsefloat;
          Alcotest.test_case "isNaN" `Quick test_global_isnan;
          Alcotest.test_case "isFinite" `Quick test_global_isfinite;
          Alcotest.test_case "constants" `Quick test_global_constants;
        ] );
      ( "prototype chain",
        [
          Alcotest.test_case "chain" `Quick test_prototype_chain;
          Alcotest.test_case "autobox" `Quick test_primitive_autobox;
          Alcotest.test_case "accessors" `Quick test_accessor_properties;
        ] );
      ( "Unicode String",
        [
          Alcotest.test_case "normalize" `Quick test_string_normalize;
          Alcotest.test_case "localeCompare" `Quick test_string_locale_compare;
        ] );
      ( "Intl",
        [
          Alcotest.test_case "namespace exists" `Quick test_intl_exists;
          Alcotest.test_case "constructors exist" `Quick
            test_intl_constructors_exist;
          Alcotest.test_case "getCanonicalLocales" `Quick
            test_intl_get_canonical_locales;
        ] );
    ]
