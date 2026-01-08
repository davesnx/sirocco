(** File Watcher - Platform-agnostic interface for file system watching

    Uses inotify on Linux and kqueue on macOS.
*)

type t

type event = {
  event_type : string;  (* "change" or "rename" *)
  filename : string option;
}

(* External C functions *)
external create_raw : string -> t = "caml_watch_create"
external fd_raw : t -> int = "caml_watch_fd"
external read_events_raw : t -> (string * string option) list = "caml_watch_read_events"
external close_raw : t -> unit = "caml_watch_close"

let create path = create_raw path

let fd t = fd_raw t

let read_events t =
  List.map (read_events_raw t) ~f:(fun (event_type, filename) ->
    { event_type; filename }
  )

let close t = close_raw t


