(** Constant pool for a bytecode function.

    See {!Constant_table} for documentation. *)

type entry =
  | CNumber of float
  | CString of string
  | CBytecodeOffset of int
  | CScopeNames of string array
  | CRegex of { pattern : string; flags : string }
  | CFunction of int

type table = { entries : entry array }
type t = table

let empty = { entries = [||] }
let get t idx = t.entries.(idx)
let length t = Array.length t.entries

module Builder = struct
  (* Deduplication tables *)
  type dedup = {
    numbers : (int64, int) Hashtbl.t; (* raw bits -> index *)
    strings : (string, int) Hashtbl.t;
    offsets : (int, int) Hashtbl.t;
  }

  type slot = Filled of entry | Reserved
  type t = { mutable slots : slot array; mutable count : int; dedup : dedup }

  let create () =
    {
      slots = Array.make 64 Reserved;
      count = 0;
      dedup =
        {
          numbers = Hashtbl.create 32;
          strings = Hashtbl.create 64;
          offsets = Hashtbl.create 16;
        };
    }

  let ensure_capacity t =
    let len = Array.length t.slots in
    if t.count >= len then (
      let new_slots = Array.make (len * 2) Reserved in
      Array.blit t.slots 0 new_slots 0 len;
      t.slots <- new_slots)

  let add_entry t entry =
    ensure_capacity t;
    let idx = t.count in
    t.slots.(idx) <- Filled entry;
    t.count <- idx + 1;
    idx

  let add_number t f =
    let bits = Int64.bits_of_float f in
    match Hashtbl.find_opt t.dedup.numbers bits with
    | Some idx -> idx
    | None ->
        let idx = add_entry t (CNumber f) in
        Hashtbl.replace t.dedup.numbers bits idx;
        idx

  let add_string t s =
    match Hashtbl.find_opt t.dedup.strings s with
    | Some idx -> idx
    | None ->
        let idx = add_entry t (CString s) in
        Hashtbl.replace t.dedup.strings s idx;
        idx

  let add_bytecode_offset t off =
    match Hashtbl.find_opt t.dedup.offsets off with
    | Some idx -> idx
    | None ->
        let idx = add_entry t (CBytecodeOffset off) in
        Hashtbl.replace t.dedup.offsets off idx;
        idx

  let add_scope_names t names = add_entry t (CScopeNames names)
  let add_regex t ~pattern ~flags = add_entry t (CRegex { pattern; flags })
  let add_function t func_idx = add_entry t (CFunction func_idx)

  let reserve t =
    ensure_capacity t;
    let idx = t.count in
    t.slots.(idx) <- Reserved;
    t.count <- idx + 1;
    idx

  let commit_bytecode_offset t idx off =
    if idx < 0 || idx >= t.count then
      failwith
        (Printf.sprintf
           "Constant_table.Builder.commit_bytecode_offset: index %d out of \
            range [0, %d)"
           idx t.count);
    match t.slots.(idx) with
    | Reserved -> t.slots.(idx) <- Filled (CBytecodeOffset off)
    | Filled _ ->
        failwith
          (Printf.sprintf
             "Constant_table.Builder.commit_bytecode_offset: slot %d already \
              filled"
             idx)

  let commit_function t idx func_idx =
    if idx < 0 || idx >= t.count then
      failwith
        (Printf.sprintf
           "Constant_table.Builder.commit_function: index %d out of range [0, \
            %d)"
           idx t.count);
    match t.slots.(idx) with
    | Reserved -> t.slots.(idx) <- Filled (CFunction func_idx)
    | Filled _ ->
        failwith
          (Printf.sprintf
             "Constant_table.Builder.commit_function: slot %d already filled"
             idx)

  let build t =
    let entries =
      Array.init t.count (fun i ->
          match t.slots.(i) with
          | Filled e -> e
          | Reserved ->
              failwith
                (Printf.sprintf
                   "Constant_table.Builder.build: slot %d still reserved \
                    (uncommitted)"
                   i))
    in
    { entries }
end
