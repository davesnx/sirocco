(** Thread Pool - Worker threads for blocking I/O operations

    Provides a fixed pool of worker threads that execute blocking operations
    (like file I/O) and post completion callbacks back to the main event loop.
*)

val init : Io_backend.t -> unit
(** Initialize the thread pool with the I/O backend for wakeup notifications. *)

val submit : work:(unit -> unit) -> callback_id:int -> unit
(** [submit ~work ~callback_id] queues work to be executed on a worker thread.
    When complete, [callback_id] will be added to the completion queue. *)

val drain_completions : unit -> int list
(** Returns all completed callback_ids and clears the completion queue.
    Call from the main event loop thread. *)

val shutdown_pool : unit -> unit
(** Shutdown all worker threads. Blocks until all workers have exited. *)

val pending_count : unit -> int
(** Returns the number of pending work items.
    [@zero_alloc] - uses atomic counter for lock-free access. *)

val completion_count : unit -> int
(** Returns the number of completed items waiting to be drained.
    [@zero_alloc] - uses atomic counter for lock-free access. *)

