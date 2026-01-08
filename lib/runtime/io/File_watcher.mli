(** File Watcher - Platform-agnostic interface for file system watching *)

type t

type event = {
  event_type : string;  (** "change" or "rename" *)
  filename : string option;  (** Filename if available (inotify only) *)
}

val create : string -> t
(** [create path] creates a watcher for the given file or directory. *)

val fd : t -> int
(** [fd t] returns the file descriptor to poll for events. *)

val read_events : t -> event list
(** [read_events t] reads any pending events (non-blocking). *)

val close : t -> unit
(** [close t] closes the watcher. *)


