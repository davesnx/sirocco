(** Native Event Loop - Pure OCaml implementation using epoll/kqueue

    Replaces libuv-based event loop with direct OS syscalls for
    maximum performance and zero allocations in the hot path.
*)

val init : unit -> unit
(** Initialize the event loop. Call once at startup. *)

val run : unit -> unit
(** Run the event loop until there are no more pending operations. *)

val run_once : unit -> bool
(** Run one iteration of the event loop (non-blocking).
    Returns true if there's still pending work. *)

val set_timeout : ctx:JSC.Context.t -> callback:JSC.Object.t -> delay:int -> int
(** Set a one-shot timeout. Returns timer_id or -1 on error. *)

val set_interval : ctx:JSC.Context.t -> callback:JSC.Object.t -> delay:int -> int
(** Set a repeating interval. Returns timer_id or -1 on error. *)

val clear_timer : int -> unit
(** Clear a timer (works for both timeout and interval). *)

val submit_async :
  ctx:JSC.Context.t ->
  work:(unit -> unit) ->
  on_complete:JSC.Object.t ->
  bool
(** Submit async work to the thread pool.
    [work] is executed on a worker thread.
    [on_complete] is called on the main thread when done.
    Returns false if the callback registry is full. *)

val has_pending_work : unit -> bool
(** Check if the event loop has pending work. *)

val get_monotonic_time_ns : unit -> Int64.t
(** Get the current monotonic time in nanoseconds. *)

val io_backend : Io_backend.t Lazy.t
(** The I/O backend instance. Use this to register file descriptors. *)

val register_io_handler : (Io_backend.event array -> unit) -> unit
(** Register a handler for I/O events. Called during each event loop iteration. *)

val register_signal_handler : process:(unit -> unit) -> has_pending:(unit -> bool) -> unit
(** Register signal processing callbacks. *)

val incr_pending_io : unit -> unit
(** Increment the pending I/O counter. *)

val decr_pending_io : unit -> unit
(** Decrement the pending I/O counter. *)

