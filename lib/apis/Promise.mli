(** Promise utilities for async operations *)

type resolver = JSC.Value.t -> unit
(** Function to resolve a promise with a value *)

type rejecter = JSC.Value.t -> unit
(** Function to reject a promise with a reason *)

val make_error : JSC.Context.t -> string -> string -> JSC.Object.t
(** [make_error ctx code msg] creates a JS error object with the given code and
    message *)

val make : JSC.Context.t -> (resolver -> rejecter -> unit) -> JSC.Object.t
(** [make ctx operation] creates a promise for an async operation. The
    [operation] function receives resolve and reject callbacks. The promise is
    returned immediately, and the operation should call resolve or reject when
    complete.

    GC protection is handled automatically - resolve/reject are protected when
    the promise is created and unprotected when either is called. *)

val make_safe : JSC.Context.t -> (resolver -> rejecter -> unit) -> JSC.Object.t
(** Like [make], but catches OCaml exceptions and rejects with an error *)

val resolved : JSC.Context.t -> JSC.Value.t -> JSC.Object.t
(** Create an immediately resolved promise *)

val rejected : JSC.Context.t -> JSC.Value.t -> JSC.Object.t
(** Create an immediately rejected promise *)
