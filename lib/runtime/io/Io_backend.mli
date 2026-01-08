(** I/O Backend - Platform-agnostic interface for I/O multiplexing

    Abstracts over epoll (Linux) and kqueue (macOS) for efficient
    event-driven I/O.

    OxCaml features:
    - [@zero_alloc] on wrapper functions that don't allocate
*)

type t
(** The I/O backend handle. *)

type event_type =
  | Read
  | Write
  | ReadWrite

type event = {
  fd : int;
  readable : bool;
  writable : bool;
  error : bool;
}
(** An I/O event returned from poll. *)

val create : unit -> t
(** Create a new I/O backend instance. *)

val[@zero_alloc] add : t -> fd:int -> event_type -> unit
(** [add backend ~fd event_type] registers a file descriptor for monitoring. *)

val[@zero_alloc] modify : t -> fd:int -> event_type -> unit
(** [modify backend ~fd event_type] changes what events to monitor. *)

val[@zero_alloc] remove : t -> fd:int -> unit
(** [remove backend ~fd] stops monitoring a file descriptor. *)

val poll : t -> timeout_ms:int -> event array
(** [poll backend ~timeout_ms] waits for events.
    [timeout_ms = -1] blocks indefinitely.
    [timeout_ms = 0] returns immediately (non-blocking).
    Returns array of ready events. Note: allocates the event array. *)

val[@zero_alloc] close : t -> unit
(** [close backend] releases resources. *)

val[@zero_alloc] wakeup_fd : t -> int
(** Returns a file descriptor that can be written to wake up a blocking poll. *)

val[@zero_alloc] wakeup : t -> unit
(** Wake up a blocking poll call from another thread. *)

val[@zero_alloc] consume_wakeup : t -> unit
(** Clear the wakeup signal after being woken. *)
