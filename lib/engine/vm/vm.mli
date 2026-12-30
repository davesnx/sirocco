(** Bytecode virtual machine for the JavaScript engine.

    Executes bytecode produced by the Phase 3 compiler. Implements the core
    dispatch loop, stack frames, type conversions, and abstract operations.

    The milestone for this phase: [console.log("hello world")] works. *)

open Engine_value

(** {1 Execution Context} *)

type context
(** The execution context holds the global object, native function registry, and
    other state shared across all code execution. *)

val create_context : unit -> context
(** Create a fresh execution context with a bare global object and all built-in
    objects (Object, Array, String, Number, Boolean, Error, Math, JSON, etc.). *)

val global_object : context -> Js_object.t
(** Return the global object for this context. *)

val intrinsics : context -> Engine_builtins.Intrinsics.t
(** Return the intrinsics registry for this context. *)

(** {1 Native Function Registration} *)

type native_fn =
  context -> this:Value.t -> args:Value.t array -> (Value.t, Value.t) Result.t
(** Signature for native functions callable from JS. *)

val register_global : context -> string -> native_fn -> unit
(** Register a native function as a property of the global object. *)

val register_on_object : context -> Js_object.t -> string -> native_fn -> unit
(** Register a native function as a property of a specific object. *)

val register_on_object_with_length :
  context -> Js_object.t -> string -> length:int -> native_fn -> unit
(** Register a native function with specific [.length] as a property of a
    specific object. *)

exception Js_throw of Value.t
(** Exception used to implement JS [throw]. Native functions may raise this to
    throw a JS exception value. *)

val type_error : context -> string -> Value.t
(** Create a TypeError value with the given message. *)

val reference_error : context -> string -> Value.t
(** Create a ReferenceError value with the given message. *)

val range_error : context -> string -> Value.t
(** Create a RangeError value with the given message. *)

(** {1 Execution} *)

val eval_source : context -> string -> (Value.t, string) Result.t
(** Parse, compile, and execute a JS source string. Returns the completion
    value, or an error message. *)

val execute_program :
  context ->
  Engine_bytecode.Bytecode_function.program ->
  (Value.t, Value.t) Result.t
(** Execute a compiled bytecode program. Returns [Ok value] for normal
    completion or [Error exn_value] for uncaught exceptions. *)

val execute_module_function :
  context ->
  Engine_bytecode.Bytecode_function.program ->
  scope:Value.environment ->
  (Value.t, Value.t) Result.t
(** Execute a compiled module program in the given module environment. Used by
    the module executor to run module bodies. *)

val set_dynamic_import_handler :
  context ->
  (context ->
  referrer:string ->
  specifier:string ->
  (Value.t, Value.t) Result.t) ->
  unit
(** Register a handler for dynamic [import()] expressions. The handler receives
    the referrer module path and the specifier string, and must synchronously
    return the namespace value or an error. *)

(** {1 Execution Profiling} *)

type profile_data
(** Profiling data collected during execution. Contains per-opcode instruction
    counts, function call counts, and property lookup counts. *)

val enable_profiling : unit -> profile_data
(** Enable profiling. Returns the profile data record that will be populated
    during execution. Call before [eval_source] or [execute_program]. *)

val disable_profiling : unit -> unit
(** Disable profiling. *)

val get_profile_report : profile_data -> string
(** Generate a human-readable profile report string from collected data. *)
