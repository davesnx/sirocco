(** JavaScript Symbol primitive — ES2024 6.1.5 *)

type t = { id : int; description : string option }

(* Monotonically increasing counter for unique IDs.
   Well-known symbols get negative IDs so they don't collide with user symbols. *)
let next_id = ref 0

let create description =
  let id = !next_id in
  incr next_id;
  { id; description }

let equal a b = Int.equal a.id b.id
let hash t = Hashtbl.hash t.id

let pp fmt t =
  match t.description with
  | None -> Format.fprintf fmt "Symbol()"
  | Some d -> Format.fprintf fmt "Symbol(%s)" d

(* Well-known symbols use negative IDs, allocated at module init time *)
let well_known_id = ref (-1)

let create_well_known name =
  let id = !well_known_id in
  decr well_known_id;
  { id; description = Some name }

let has_instance = create_well_known "Symbol.hasInstance"
let is_concat_spreadable = create_well_known "Symbol.isConcatSpreadable"
let iterator = create_well_known "Symbol.iterator"
let async_iterator = create_well_known "Symbol.asyncIterator"
let match_ = create_well_known "Symbol.match"
let match_all = create_well_known "Symbol.matchAll"
let replace = create_well_known "Symbol.replace"
let search = create_well_known "Symbol.search"
let species = create_well_known "Symbol.species"
let split = create_well_known "Symbol.split"
let to_primitive = create_well_known "Symbol.toPrimitive"
let to_string_tag = create_well_known "Symbol.toStringTag"
let unscopables = create_well_known "Symbol.unscopables"

(* Global symbol registry for Symbol.for / Symbol.keyFor *)
let registry_by_key : (string, t) Hashtbl.t = Hashtbl.create 32
let registry_by_id : (int, string) Hashtbl.t = Hashtbl.create 32

let for_ key =
  match Hashtbl.find_opt registry_by_key key with
  | Some sym -> sym
  | None ->
      let sym = create (Some key) in
      Hashtbl.replace registry_by_key key sym;
      Hashtbl.replace registry_by_id sym.id key;
      sym

let key_for sym = Hashtbl.find_opt registry_by_id sym.id
