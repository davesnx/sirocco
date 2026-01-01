(* JavaScriptCore bindings using direct C stubs *)

type ptr = nativeint

external null_ptr : unit -> ptr = "caml_jsc_null_ptr"
external is_null_ptr : ptr -> bool = "caml_jsc_is_null_ptr" [@@noalloc]

let _null = null_ptr ()

module PropertyAttribute = struct
  let none = 0
  let read_only = 1 lsl 1
  let dont_enum = 1 lsl 2
  let dont_delete = 1 lsl 3
end

module String = struct
  type t = ptr

  external of_string : string -> t = "caml_jsc_string_create_utf8"
  external release : t -> unit = "caml_jsc_string_release"
  external _get_length : t -> int = "caml_jsc_string_get_length" [@@noalloc]
  external to_string : t -> string = "caml_jsc_string_to_ocaml"
end

module Context = struct
  type t = ptr

  external create : unit -> t = "caml_jsc_global_context_create"
  external release : t -> unit = "caml_jsc_global_context_release"
  external global_object : t -> ptr = "caml_jsc_context_get_global_object"

  let to_nativeint (ctx : t) : nativeint = ctx
end

module Value = struct
  type t = ptr
  type value_type = Undefined | Null | Boolean | Number | String | Object

  external is_undefined : Context.t -> t -> bool = "caml_jsc_value_is_undefined"
  [@@noalloc]

  external is_null : Context.t -> t -> bool = "caml_jsc_value_is_null"
  [@@noalloc]

  external is_boolean : Context.t -> t -> bool = "caml_jsc_value_is_boolean"
  [@@noalloc]

  external is_number : Context.t -> t -> bool = "caml_jsc_value_is_number"
  [@@noalloc]

  external is_string : Context.t -> t -> bool = "caml_jsc_value_is_string"
  [@@noalloc]

  external is_object : Context.t -> t -> bool = "caml_jsc_value_is_object"
  [@@noalloc]

  let get_type ctx v =
    if is_undefined ctx v then Undefined
    else if is_null ctx v then Null
    else if is_boolean ctx v then Boolean
    else if is_number ctx v then Number
    else if is_string ctx v then String
    else Object

  external to_bool : Context.t -> t -> bool = "caml_jsc_value_to_boolean"
  external to_number : Context.t -> t -> float = "caml_jsc_value_to_number"

  external to_string_copy_raw : Context.t -> t -> ptr * ptr
    = "caml_jsc_value_to_string_copy"

  let to_string ctx v =
    let js_str, _exn = to_string_copy_raw ctx v in
    let result = String.to_string js_str in
    String.release js_str;
    result

  external make_undefined : Context.t -> t = "caml_jsc_value_make_undefined"
  external make_null : Context.t -> t = "caml_jsc_value_make_null"
  external make_bool : Context.t -> bool -> t = "caml_jsc_value_make_boolean"
  external make_number : Context.t -> float -> t = "caml_jsc_value_make_number"

  external make_string_raw : Context.t -> String.t -> t
    = "caml_jsc_value_make_string"

  let make_string ctx s =
    let js_str = String.of_string s in
    let v = make_string_raw ctx js_str in
    String.release js_str;
    v

  external protect : Context.t -> t -> unit = "caml_jsc_value_protect"
  external unprotect : Context.t -> t -> unit = "caml_jsc_value_unprotect"

  let to_nativeint (v : t) : nativeint = v
end

module Object = struct
  type t = ptr

  external make : Context.t -> t = "caml_jsc_object_make"

  external get_property_noexn : Context.t -> t -> String.t -> Value.t
    = "caml_jsc_object_get_property_noexn"

  external set_property_noexn :
    Context.t -> t -> String.t -> Value.t -> int -> unit
    = "caml_jsc_object_set_property_noexn"

  external has_property_raw : Context.t -> t -> String.t -> bool
    = "caml_jsc_object_has_property"
  [@@noalloc]

  let get_property ctx obj name =
    let js_name = String.of_string name in
    let result = get_property_noexn ctx obj js_name in
    String.release js_name;
    result

  let set_property ?(attributes = PropertyAttribute.none) ctx obj name value =
    let js_name = String.of_string name in
    set_property_noexn ctx obj js_name value attributes;
    String.release js_name

  let has_property ctx obj name =
    let js_name = String.of_string name in
    let result = has_property_raw ctx obj js_name in
    String.release js_name;
    result

  external get_property_at_index : Context.t -> t -> int -> Value.t
    = "caml_jsc_object_get_property_at_index_noexn"

  external set_property_at_index : Context.t -> t -> int -> Value.t -> unit
    = "caml_jsc_object_set_property_at_index_noexn"

  type callback = Context.t -> Value.t array -> Value.t

  let callback_registry : (nativeint, callback) Hashtbl.t =
    Hashtbl.create (module Nativeint)

  let lookup_callback fn_ptr = Hashtbl.find callback_registry fn_ptr

  let () = Stdlib.Callback.register "jsc_lookup_callback" lookup_callback
  [@@alert "-unsafe_multidomain"]

  external make_function_with_callback_raw : Context.t -> String.t option -> t
    = "caml_jsc_object_make_function_with_callback"

  let make_function_with_callback ctx name callback =
    let js_name = Option.map ~f:String.of_string name in
    let fn = make_function_with_callback_raw ctx js_name in
    Option.iter js_name ~f:String.release;
    Hashtbl.set callback_registry ~key:fn ~data:callback;
    fn

  external call_as_function_raw :
    Context.t -> t -> t option -> Value.t array -> ptr * ptr
    = "caml_jsc_object_call_as_function"

  let call_as_function ctx fn ?this args =
    let result, exn = call_as_function_raw ctx fn this args in
    if is_null_ptr exn then Ok result else Error exn

  external is_function : Context.t -> t -> bool = "caml_jsc_object_is_function"
  [@@noalloc]

  external make_array : Context.t -> Value.t array -> t
    = "caml_jsc_object_make_array_noexn"

  external is_array : Context.t -> Value.t -> bool = "caml_jsc_value_is_array"
  [@@noalloc]
end

module Promise = struct
  type deferred = { promise : Object.t; resolve : Object.t; reject : Object.t }

  external make_deferred_raw : Context.t -> ptr * ptr * ptr * ptr
    = "caml_jsc_object_make_deferred_promise"

  let make_deferred ctx =
    let promise, resolve, reject, exn = make_deferred_raw ctx in
    if is_null_ptr exn then Ok { promise; resolve; reject } else Error exn

  let resolve ctx deferred value =
    Object.call_as_function ctx deferred.resolve [| value |]

  let reject ctx deferred reason =
    Object.call_as_function ctx deferred.reject [| reason |]
end

(* Lazy exception parsing - only extracts properties when to_string is called *)
module Exception = struct
  type t = {
    ctx : Context.t;
    exn_value : Value.t;
    mutable parsed : parsed_exception option;
  }

  and parsed_exception = {
    message : string;
    line : int option;
    column : int option;
    source_url : string option;
  }

  let parse_exception ctx exn_value =
    (* Use Value.to_string which uses JSValueToStringCopy - safer than
       accessing object properties which can crash on Linux JSC *)
    let message = Value.to_string ctx exn_value in
    { message; line = None; column = None; source_url = None }

  let get_parsed t =
    match t.parsed with
    | Some p -> p
    | None ->
        let p = parse_exception t.ctx t.exn_value in
        t.parsed <- Some p;
        p

  let of_js_value ctx exn_value =
    Value.protect ctx exn_value;
    { ctx; exn_value; parsed = None }

  (* Exception converted to string in C to avoid GC issues with Linux JSC *)
  let of_string message =
    {
      ctx = Nativeint.zero;
      exn_value = Nativeint.zero;
      parsed = Some { message; line = None; column = None; source_url = None };
    }

  let to_string t =
    let p = get_parsed t in
    let location =
      match (p.line, p.column, p.source_url) with
      | Some line, Some col, Some url ->
          Printf.sprintf " at %s:%d:%d" url line col
      | Some line, Some col, None ->
          Printf.sprintf " at line %d, column %d" line col
      | Some line, None, Some url -> Printf.sprintf " at %s:%d" url line
      | Some line, None, None -> Printf.sprintf " at line %d" line
      | None, _, Some url -> Printf.sprintf " in %s" url
      | None, _, None -> ""
    in
    p.message ^ location

  let message t = (get_parsed t).message
  let line t = (get_parsed t).line
  let column t = (get_parsed t).column
  let source_url t = (get_parsed t).source_url
end

exception Js_exception of Exception.t

(* Returns (result_ptr, exception_string) where exception_string is "" if no error *)
external evaluate_script_raw : Context.t -> String.t -> ptr * string
  = "caml_jsc_evaluate_script"

let eval ctx script =
  let js_script = String.of_string script in
  let result, exn_str = evaluate_script_raw ctx js_script in
  String.release js_script;
  if Base.String.is_empty exn_str then Ok result
  else Error (Exception.of_string exn_str)

let eval_exn ctx script =
  match eval ctx script with
  | Ok result -> result
  | Error exn -> raise (Js_exception exn)

let with_structured_exception ctx result =
  match result with
  | Ok v -> Ok v
  | Error exn_value -> Error (Exception.of_js_value ctx exn_value)

let call_function ctx fn ?this args =
  with_structured_exception ctx (Object.call_as_function ctx fn ?this args)

let call_function_exn ctx fn ?this args =
  match call_function ctx fn ?this args with
  | Ok result -> result
  | Error exn -> raise (Js_exception exn)
