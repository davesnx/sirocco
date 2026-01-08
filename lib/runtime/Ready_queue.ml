(* Ring buffer for pending callbacks *)

let capacity = 4096
let mask = capacity - 1

(* Ring buffer storage *)
let buffer : int array = Array.create ~len:capacity (-1)

(* Head (read) and tail (write) positions *)
let head = ref 0
let tail = ref 0

let[@zero_alloc] is_empty () = !head = !tail

let[@zero_alloc] is_full () =
  ((!tail + 1) land mask) = !head

let[@zero_alloc] length () =
  (!tail - !head + capacity) land mask

let[@zero_alloc] push callback_id =
  if is_full () then false
  else begin
    buffer.(!tail) <- callback_id;
    tail := (!tail + 1) land mask;
    true
  end

let[@zero_alloc] pop_idx () =
  if is_empty () then -1
  else begin
    let id = buffer.(!head) in
    head := (!head + 1) land mask;
    id
  end

let[@zero_alloc] clear () =
  head := 0;
  tail := 0
