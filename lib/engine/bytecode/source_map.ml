open Engine_ast

(** Source map: bytecode offset -> source location mapping.

    See {!Source_map} for documentation. *)

type map_entry = { bytecode_offset : int; loc : Location.t }
type source_map = { entries : map_entry array }
type t = source_map

let empty = { entries = [||] }

let find t offset =
  if Array.length t.entries = 0 then None
  else
    (* Binary search for the largest entry with offset <= target *)
    let lo = ref 0 in
    let hi = ref (Array.length t.entries - 1) in
    let result = ref None in
    while !lo <= !hi do
      let mid = !lo + ((!hi - !lo) / 2) in
      if t.entries.(mid).bytecode_offset <= offset then (
        result := Some t.entries.(mid).loc;
        lo := mid + 1)
      else hi := mid - 1
    done;
    !result

module Builder = struct
  type t = { mutable entries : map_entry list }

  let create () = { entries = [] }

  let add t ~bytecode_offset ~loc =
    t.entries <- { bytecode_offset; loc } :: t.entries

  let build t : source_map =
    let entries = t.entries |> List.rev |> Array.of_list in
    { entries }
end
