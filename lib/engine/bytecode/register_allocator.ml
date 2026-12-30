(** Temporary register allocator for the bytecode compiler.

    See {!Register_allocator} for documentation. *)

type t = {
  num_local_registers : int;
  mutable num_allocated : int;
  mutable max_allocated : int;
}

let create ~num_local_registers =
  {
    num_local_registers;
    num_allocated = num_local_registers;
    max_allocated = num_local_registers;
  }

let allocate t =
  let index = t.num_allocated in
  t.num_allocated <- index + 1;
  if t.num_allocated > t.max_allocated then t.max_allocated <- t.num_allocated;
  (* Safety check: ExtraWide register encoding limit *)
  if index > 0x7FFF_FFFE then failwith "Register_allocator: too many registers";
  Instruction.encode_local index

let allocate_consecutive t n =
  if n <= 0 then
    failwith "Register_allocator.allocate_consecutive: n must be > 0";
  let first_index = t.num_allocated in
  t.num_allocated <- first_index + n;
  if t.num_allocated > t.max_allocated then t.max_allocated <- t.num_allocated;
  if first_index + n - 1 > 0x7FFF_FFFE then
    failwith "Register_allocator: too many registers";
  Instruction.encode_local first_index

let release t reg =
  match Instruction.decode_register reg with
  | `Local index when index >= t.num_local_registers ->
      (* LIFO: the released register should be the last allocated *)
      if index <> t.num_allocated - 1 then
        failwith
          (Printf.sprintf
             "Register_allocator.release: expected r%d but got r%d (LIFO \
              violation)"
             (t.num_allocated - 1) index);
      t.num_allocated <- t.num_allocated - 1
  | _ ->
      (* Not a temporary — no-op *)
      ()

let max_allocated t = t.max_allocated

let is_temporary t reg =
  match Instruction.decode_register reg with
  | `Local index -> index >= t.num_local_registers
  | _ -> false

let is_empty t = t.num_allocated = t.num_local_registers
