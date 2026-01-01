(** JavaScriptCore bindings for OCaml using direct C stubs

    This provides high-performance bindings to Apple's JavaScriptCore engine.
    All pointer types are represented as nativeint for zero-cost FFI. *)

(* Disable deprecation warning for stdlib result type *)
[@@@alert "-deprecated"]

module PropertyAttribute : sig
  val none : int
  val read_only : int
  val dont_enum : int
  val dont_delete : int
end

module String : sig
  type t

  val of_string : string -> t
  val to_string : t -> string
  val release : t -> unit
end

module Context : sig
  type t

  val create : unit -> t
  val release : t -> unit
  val global_object : t -> nativeint

  val to_nativeint : t -> nativeint
  (** Get raw pointer as nativeint for interop *)
end

module Value : sig
  type t = nativeint
  type value_type = Undefined | Null | Boolean | Number | String | Object

  val get_type : Context.t -> t -> value_type
  val is_undefined : Context.t -> t -> bool
  val is_null : Context.t -> t -> bool
  val is_boolean : Context.t -> t -> bool
  val is_number : Context.t -> t -> bool
  val is_string : Context.t -> t -> bool
  val is_object : Context.t -> t -> bool
  val to_bool : Context.t -> t -> bool
  val to_number : Context.t -> t -> float
  val to_string : Context.t -> t -> string
  val make_undefined : Context.t -> t
  val make_null : Context.t -> t
  val make_bool : Context.t -> bool -> t
  val make_number : Context.t -> float -> t
  val make_string : Context.t -> string -> t
  val protect : Context.t -> t -> unit
  val unprotect : Context.t -> t -> unit

  val to_nativeint : t -> nativeint
  (** Get raw pointer as nativeint for interop *)
end

module Object : sig
  type t = nativeint

  type callback = Context.t -> Value.t array -> Value.t
  (** Callback type: context -> arguments -> result *)

  val make : Context.t -> t
  val get_property : Context.t -> t -> string -> Value.t

  val set_property :
    ?attributes:int -> Context.t -> t -> string -> Value.t -> unit

  val has_property : Context.t -> t -> string -> bool
  val get_property_at_index : Context.t -> t -> int -> Value.t
  val set_property_at_index : Context.t -> t -> int -> Value.t -> unit
  val make_function_with_callback : Context.t -> string option -> callback -> t

  val call_as_function :
    Context.t -> t -> ?this:t -> Value.t array -> (Value.t, Value.t) result
  (** Call a JS function. Returns [Error exn_value] if the function throws,
      where [exn_value] is the raw JS exception value. *)

  val is_function : Context.t -> t -> bool
  val make_array : Context.t -> Value.t array -> t
  val is_array : Context.t -> Value.t -> bool
end

module Promise : sig
  type deferred = { promise : Object.t; resolve : Object.t; reject : Object.t }

  val make_deferred : Context.t -> (deferred, Value.t) result
  (** Create a deferred promise. Returns the promise object along with its
      resolve and reject functions. The caller is responsible for protecting
      resolve/reject from GC if storing them for async use. *)

  val resolve : Context.t -> deferred -> Value.t -> (Value.t, Value.t) result
  (** Resolve a deferred promise with a value. *)

  val reject : Context.t -> deferred -> Value.t -> (Value.t, Value.t) result
  (** Reject a deferred promise with a reason. *)
end

module Exception : sig
  type t
  (** Lazy exception type - properties are only parsed when accessed *)

  val of_js_value : Context.t -> Value.t -> t
  (** Create exception from raw JS value. Does NOT parse immediately. *)

  val to_string : t -> string
  (** Convert to string. Parses the exception lazily on first access. *)

  val message : t -> string
  (** Get the exception message. Parses lazily. *)

  val line : t -> int option
  (** Get the line number if available. Parses lazily. *)

  val column : t -> int option
  (** Get the column number if available. Parses lazily. *)

  val source_url : t -> string option
  (** Get the source URL if available. Parses lazily. *)
end

exception Js_exception of Exception.t

val eval : Context.t -> string -> (Value.t, Exception.t) result
(** Evaluate a JavaScript script. Returns [Error exn] if evaluation throws. *)

val eval_exn : Context.t -> string -> Value.t
(** Evaluate a JavaScript script. Raises [Js_exception] if evaluation throws. *)

val with_structured_exception :
  Context.t -> (Value.t, Value.t) result -> (Value.t, Exception.t) result
(** Convert a raw exception result to a structured exception result. *)

val call_function :
  Context.t ->
  Object.t ->
  ?this:Object.t ->
  Value.t array ->
  (Value.t, Exception.t) result
(** Call a JS function with structured exception handling. *)

val call_function_exn :
  Context.t -> Object.t -> ?this:Object.t -> Value.t array -> Value.t
(** Call a JS function. Raises [Js_exception] if the function throws. *)
