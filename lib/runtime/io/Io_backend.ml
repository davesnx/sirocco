(** I/O Backend - Platform-agnostic interface for I/O multiplexing

    Uses epoll on Linux and kqueue on macOS for efficient event-driven I/O.

    OxCaml features used:
    - [@zero_alloc] on wrapper functions with [@@noalloc] externals
*)

type t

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

(* External C functions - marked [@@noalloc] where they don't allocate *)
external create_raw : unit -> t = "caml_io_backend_create"
external add_raw : t -> int -> int -> unit = "caml_io_backend_add" [@@noalloc]
external modify_raw : t -> int -> int -> unit = "caml_io_backend_modify" [@@noalloc]
external remove_raw : t -> int -> unit = "caml_io_backend_remove" [@@noalloc]
external poll_raw : t -> int -> event array = "caml_io_backend_poll"
external close_raw : t -> unit = "caml_io_backend_close" [@@noalloc]
external wakeup_fd_raw : t -> int = "caml_io_backend_wakeup_fd" [@@noalloc]
external wakeup_raw : t -> unit = "caml_io_backend_wakeup" [@@noalloc]
external consume_wakeup_raw : t -> unit = "caml_io_backend_consume_wakeup" [@@noalloc]

let[@zero_alloc] event_type_to_int = function
  | Read -> 0
  | Write -> 1
  | ReadWrite -> 2

let create () = create_raw ()

let[@zero_alloc] add t ~fd event_type =
  add_raw t fd (event_type_to_int event_type)

let[@zero_alloc] modify t ~fd event_type =
  modify_raw t fd (event_type_to_int event_type)

let[@zero_alloc] remove t ~fd =
  remove_raw t fd

let poll t ~timeout_ms =
  poll_raw t timeout_ms

let[@zero_alloc] close t = close_raw t

let[@zero_alloc] wakeup_fd t = wakeup_fd_raw t

let[@zero_alloc] wakeup t = wakeup_raw t

let[@zero_alloc] consume_wakeup t = consume_wakeup_raw t
