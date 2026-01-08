(** Runtime - Main orchestration for the Sirocco JavaScript runtime *)

type t
(** The runtime instance type *)

val create : unit -> t
(** Create a new runtime instance *)

val eval : t -> string -> (JSC.Value.t, JSC.Exception.t) Result.t
(** Execute a JavaScript string and return the result. Returns [Error exn] if
    evaluation throws. *)

val eval_exn : t -> string -> JSC.Value.t
(** Execute a JavaScript string and return the result. Raises [JSC.Js_exception]
    if evaluation throws. *)

val eval_file : t -> string -> (JSC.Value.t, JSC.Exception.t) Result.t
(** Execute a JavaScript file and return the result. Returns [Error exn] if
    evaluation throws. *)

val eval_file_exn : t -> string -> JSC.Value.t
(** Execute a JavaScript file and return the result. Raises [JSC.Js_exception]
    if evaluation throws. *)

val run_loop : unit -> unit
(** Run the event loop until all pending operations complete *)

val release : t -> unit
(** Release runtime resources *)

val context : t -> JSC.Context.t
(** Get the underlying JSC context *)

val run_file : t -> string -> unit
(** Execute a JavaScript file, run the event loop, and release resources. Raises
    [JSC.Js_exception] if script throws an uncaught exception. *)
