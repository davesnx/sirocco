(** Source locations.

    Stores line/column positions matching what flow_parser provides. Can be
    converted to byte offsets on demand for compact storage. *)

type position = { line : int;  (** 1-indexed *) column : int  (** 0-indexed *) }

type t = {
  start : position;  (** inclusive *)
  end_ : position;  (** exclusive *)
}

let none = { start = { line = 0; column = 0 }; end_ = { line = 0; column = 0 } }

let pp fmt { start; end_ } =
  Format.fprintf fmt "%d:%d-%d:%d" start.line start.column end_.line end_.column

(** Convert a Flow_parser [Loc.t] to our [Location.t]. *)
let of_flow_loc (loc : Loc.t) : t =
  {
    start = { line = loc.start.line; column = loc.start.column };
    end_ = { line = loc._end.line; column = loc._end.column };
  }
