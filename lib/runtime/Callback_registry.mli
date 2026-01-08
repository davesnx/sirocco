(** Callback Registry - Maps callback IDs to JS callbacks

    Pre-allocated storage for JavaScript callbacks that need to be
    invoked from the event loop. Handles GC protection automatically.

    OxCaml features:
    - [@zero_alloc] on lookup and count functions
    - is_valid for zero-alloc existence check
    - get_ctx_unsafe/get_callback_unsafe for zero-alloc access
*)

val register : ctx:JSC.Context.t -> callback:JSC.Object.t -> int
(** [register ~ctx ~callback] stores a callback and protects it from GC.
    Returns callback_id (>= 0) on success, -1 if registry is full. *)

val unregister : int -> bool
(** [unregister callback_id] removes a callback and unprotects it from GC.
    Returns true if the callback was found and removed. *)

val[@zero_alloc] is_valid : int -> bool
(** [is_valid callback_id] returns true if the callback is registered.
    Zero-alloc - use before get_*_unsafe for hot paths. *)

val[@zero_alloc] get_ctx_unsafe : int -> JSC.Context.t
(** [get_ctx_unsafe callback_id] returns the context for a callback.
    Caller must ensure [is_valid callback_id] first! *)

val[@zero_alloc] get_callback_unsafe : int -> JSC.Object.t
(** [get_callback_unsafe callback_id] returns the callback object.
    Caller must ensure [is_valid callback_id] first! *)

val get : int -> (JSC.Context.t * JSC.Object.t) option
(** [get callback_id] returns the context and callback if still registered.
    Note: Allocates Some/None. Use is_valid + get_*_unsafe for zero-alloc. *)

val invoke : int -> unit
(** [invoke callback_id] calls the callback if it exists.
    Prints error to stderr if the callback throws. *)

val invoke_and_unregister : int -> unit
(** [invoke_and_unregister callback_id] calls the callback and then removes it.
    Use for one-shot callbacks like setTimeout. *)

val[@zero_alloc] count : unit -> int
(** Returns the number of registered callbacks. *)
