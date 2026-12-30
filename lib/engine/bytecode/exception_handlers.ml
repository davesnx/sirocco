(** Exception handler table for a bytecode function.

    See {!Exception_handlers} for documentation. *)

type handler = {
  start_offset : int;
  end_offset : int;
  handler_offset : int;
  error_register : Instruction.register option;
}

type table = { handlers : handler list }
type t = table

let empty = { handlers = [] }
let handlers t = t.handlers

let find_handler t pc =
  (* Find the innermost handler covering the given PC. When handlers are
     nested, the inner handler is added to the list first (during generation
     of the inner try block). We search from the end of the list so that
     the last-added handler matching the PC wins.
     
     Actually, since inner handlers are added FIRST and outer handlers LAST,
     we want the handler with the smallest range. Among handlers that cover
     this PC, pick the one with the largest start_offset (innermost). *)
  List.fold_left
    (fun best h ->
      if pc >= h.start_offset && pc < h.end_offset then
        match best with
        | None -> Some h
        | Some b ->
            (* Prefer the handler with the smaller range (innermost) *)
            if h.end_offset - h.start_offset < b.end_offset - b.start_offset
            then Some h
            else Some b
      else best)
    None t.handlers

module Builder = struct
  type t = { mutable entries : handler list }

  let create () = { entries = [] }

  let add t ~start_offset ~end_offset ~handler_offset ~error_register =
    t.entries <-
      t.entries
      @ [ { start_offset; end_offset; handler_offset; error_register } ]

  let build t = { handlers = t.entries }
end
