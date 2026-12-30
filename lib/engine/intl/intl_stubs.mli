(** Stub implementations for ECMA-402 Intl APIs.

    Provides the Intl namespace object with stub constructors that throw on
    invocation. Feature detection works but actual Intl operations require an
    ICU4X backend. *)

open Engine_value

val create_intl_object :
  object_prototype:Js_object.t -> function_prototype:Js_object.t -> Js_object.t
(** Create the Intl namespace object with all stub constructors. *)

val locale_compare : string -> string -> int
(** Locale-independent string comparison fallback. Returns -1, 0, or 1. Uses
    Unicode code point ordering since ICU4X is not available. *)
