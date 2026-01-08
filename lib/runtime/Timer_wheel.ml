(* Timer Wheel - O(1) timer operations using hierarchical timing wheels

   Design:
   - Wheel 1: 256 slots, 1ms resolution (covers 256ms)
   - Wheel 2: 64 slots, 256ms resolution (covers ~16s)
   - Overflow list: For timers > 16s (rare case)
*)

type timer_slot = {
  mutable deadline_ns : int64#;
  mutable callback_id : int;
  mutable repeat_ns : int64#;
  mutable generation : int;
  mutable next : int;
}

let wheel1_bits = 8
let wheel1_size = 1 lsl wheel1_bits
let wheel1_mask = wheel1_size - 1
let wheel1_resolution_ns_boxed = 1_000_000L

let wheel2_bits = 6
let wheel2_size = 1 lsl wheel2_bits
let wheel2_mask = wheel2_size - 1
let wheel2_resolution_ns_boxed = Int64.(wheel1_resolution_ns_boxed * of_int wheel1_size)
let max_wheel_ns_boxed = Int64.(wheel2_resolution_ns_boxed * of_int wheel2_size)
let max_timers = 8192

let timer_slots : timer_slot array =
  Array.init max_timers ~f:(fun _ -> {
    deadline_ns = #0L;
    callback_id = -1;
    repeat_ns = #0L;
    generation = 0;
    next = -1;
  })

(* Free list for timer slot allocation *)
let free_head = ref 0
let () =
  for i = 0 to max_timers - 2 do
    timer_slots.(i).next <- i + 1
  done;
  timer_slots.(max_timers - 1).next <- -1

(* Wheel buckets - each slot is head of linked list *)
let wheel1 : int array = Array.create ~len:wheel1_size (-1)
let wheel2 : int array = Array.create ~len:wheel2_size (-1)

(* Overflow list for very long timers *)
let overflow_head = ref (-1)

(* Current position in wheels *)
let wheel1_pos = ref 0
let wheel2_pos = ref 0

let current_time_ns = ref 0L
let last_tick_ns = ref 0L

(* Statistics *)
let active_timers = ref 0

(* Allocate a slot from the free list. Returns index or -1 if none available.
   Using -1 sentinel instead of option to avoid allocation. *)
let[@zero_alloc] alloc_slot_idx () : int =
  let idx = !free_head in
  if idx < 0 then -1
  else begin
    let slot = timer_slots.(idx) in
    free_head := slot.next;
    slot.next <- -1;
    slot.generation <- slot.generation + 1;
    idx
  end

let[@zero_alloc] free_slot idx =
  if idx >= 0 && idx < max_timers then begin
    let slot = timer_slots.(idx) in
    slot.callback_id <- -1;
    slot.next <- !free_head;
    free_head := idx
  end

let[@zero_alloc] insert_into_wheel idx (deadline_ns : int64#) =
  let now = Int64_u.of_int64 !current_time_ns in
  let delta = Int64_u.O.(-) deadline_ns now in
  let wheel1_res = Int64_u.of_int64 wheel1_resolution_ns_boxed in
  let wheel2_res = Int64_u.of_int64 wheel2_resolution_ns_boxed in
  let max_wheel = Int64_u.of_int64 max_wheel_ns_boxed in
  let zero = Int64_u.of_int64 0L in

  if Int64_u.compare delta zero <= 0 then begin
    (* Already expired, put in current wheel1 slot *)
    let pos = !wheel1_pos in
    timer_slots.(idx).next <- wheel1.(pos);
    wheel1.(pos) <- idx
  end
  else if Int64_u.compare delta wheel2_res < 0 then begin
    (* Fits in wheel1 *)
    let ticks = Int64_u.to_int_trunc (Int64_u.O.(/) delta wheel1_res) in
    let pos = (!wheel1_pos + ticks) land wheel1_mask in
    timer_slots.(idx).next <- wheel1.(pos);
    wheel1.(pos) <- idx
  end
  else if Int64_u.compare delta max_wheel < 0 then begin
    (* Fits in wheel2 *)
    let ticks = Int64_u.to_int_trunc (Int64_u.O.(/) delta wheel2_res) in
    let pos = (!wheel2_pos + ticks) land wheel2_mask in
    timer_slots.(idx).next <- wheel2.(pos);
    wheel2.(pos) <- idx
  end
  else begin
    (* Overflow - insert sorted by deadline *)
    timer_slots.(idx).next <- !overflow_head;
    overflow_head := idx
  end

let insert ~deadline_ns:(deadline_boxed : Int64.t) ~callback_id ~repeat_ns:(repeat_boxed : Int64.t) =
  let idx = alloc_slot_idx () in
  if idx < 0 then -1
  else begin
    let slot = timer_slots.(idx) in
    let deadline_ns = Int64_u.of_int64 deadline_boxed in
    let repeat_ns = Int64_u.of_int64 repeat_boxed in
    slot.deadline_ns <- deadline_ns;
    slot.callback_id <- callback_id;
    slot.repeat_ns <- repeat_ns;
    Int.incr active_timers;
    insert_into_wheel idx deadline_ns;
    (* Return timer_id as (idx * max_generation + generation) for ABA safety *)
    (idx lsl 16) lor (slot.generation land 0xFFFF)
  end

let cancel timer_id =
  let idx = timer_id lsr 16 in
  let gen = timer_id land 0xFFFF in
  if idx >= 0 && idx < max_timers then begin
    let slot = timer_slots.(idx) in
    if (slot.generation land 0xFFFF) = gen && slot.callback_id >= 0 then begin
      let cb_id = slot.callback_id in
      (* Mark as cancelled - will be skipped during tick *)
      slot.callback_id <- -1;
      Int.decr active_timers;
      Some cb_id
    end else None
  end else None

(* Cascade timers from wheel2 to wheel1 *)
let _cascade_wheel2 () =
  let pos = !wheel2_pos in
  let rec process idx =
    if idx >= 0 then begin
      let slot = timer_slots.(idx) in
      let next = slot.next in
      if slot.callback_id >= 0 then begin
        (* Re-insert into wheel1 *)
        insert_into_wheel idx slot.deadline_ns
      end else begin
        (* Cancelled, free it *)
        free_slot idx
      end;
      process next
    end
  in
  process wheel2.(pos);
  wheel2.(pos) <- -1

(* Cascade from overflow to wheel2 *)
let _cascade_overflow () =
  let now = Int64_u.of_int64 !current_time_ns in
  let max_wheel = Int64_u.of_int64 max_wheel_ns_boxed in
  let threshold = Int64_u.O.(+) now max_wheel in
  let rec process prev idx =
    if idx >= 0 then begin
      let slot = timer_slots.(idx) in
      let next = slot.next in
      if slot.callback_id < 0 then begin
        (* Cancelled, remove and free *)
        if prev < 0 then overflow_head := next
        else timer_slots.(prev).next <- next;
        free_slot idx;
        process prev next
      end
      else if Int64_u.compare slot.deadline_ns threshold < 0 then begin
        (* Move to wheel2 *)
        if prev < 0 then overflow_head := next
        else timer_slots.(prev).next <- next;
        insert_into_wheel idx slot.deadline_ns;
        process prev next
      end
      else
        process idx next
    end
  in
  process (-1) !overflow_head

(* Process expired timers and return their callback IDs *)
let tick ~now_ns:(now_boxed : Int64.t) =
  let now_ns = Int64_u.of_int64 now_boxed in
  current_time_ns := now_boxed;

  let expired = ref [] in

  (* Scan all wheel1 slots for expired timers *)
  for i = 0 to wheel1_size - 1 do
    let rec process prev idx =
      if idx >= 0 then begin
        let slot = timer_slots.(idx) in
        let next = slot.next in
        if slot.callback_id < 0 then begin
          (* Cancelled, remove from list and free *)
          if prev < 0 then wheel1.(i) <- next
          else timer_slots.(prev).next <- next;
          free_slot idx;
          process prev next
        end else if Int64_u.compare slot.deadline_ns now_ns <= 0 then begin
          (* Expired, remove from list *)
          if prev < 0 then wheel1.(i) <- next
          else timer_slots.(prev).next <- next;
          expired := (slot.callback_id, idx, Int64_u.to_int64 slot.repeat_ns) :: !expired;
          process prev next
        end else begin
          process idx next
        end
      end
    in
    process (-1) wheel1.(i)
  done;

  (* Also scan wheel2 for any timers that should have cascaded *)
  for i = 0 to wheel2_size - 1 do
    let rec process prev idx =
      if idx >= 0 then begin
        let slot = timer_slots.(idx) in
        let next = slot.next in
        if slot.callback_id < 0 then begin
          if prev < 0 then wheel2.(i) <- next
          else timer_slots.(prev).next <- next;
          free_slot idx;
          process prev next
        end else if Int64_u.compare slot.deadline_ns now_ns <= 0 then begin
          if prev < 0 then wheel2.(i) <- next
          else timer_slots.(prev).next <- next;
          expired := (slot.callback_id, idx, Int64_u.to_int64 slot.repeat_ns) :: !expired;
          process prev next
        end else begin
          process idx next
        end
      end
    in
    process (-1) wheel2.(i)
  done;

  (* Check overflow list too *)
  let rec process_overflow prev idx =
    if idx >= 0 then begin
      let slot = timer_slots.(idx) in
      let next = slot.next in
      if slot.callback_id < 0 then begin
        if prev < 0 then overflow_head := next
        else timer_slots.(prev).next <- next;
        free_slot idx;
        process_overflow prev next
      end else if Int64_u.compare slot.deadline_ns now_ns <= 0 then begin
        if prev < 0 then overflow_head := next
        else timer_slots.(prev).next <- next;
        expired := (slot.callback_id, idx, Int64_u.to_int64 slot.repeat_ns) :: !expired;
        process_overflow prev next
      end else begin
        process_overflow idx next
      end
    end
  in
  process_overflow (-1) !overflow_head;

  last_tick_ns := now_boxed;

  (* Process expired timers - reschedule repeating ones *)
  List.iter !expired ~f:(fun (_callback_id, idx, repeat_ns_boxed) ->
    let slot = timer_slots.(idx) in
    if Int64.(repeat_ns_boxed > 0L) then begin
      (* Repeating timer - reschedule *)
      let repeat_ns = Int64_u.of_int64 repeat_ns_boxed in
      slot.deadline_ns <- Int64_u.O.(+) now_ns repeat_ns;
      insert_into_wheel idx slot.deadline_ns
    end else begin
      (* One-shot timer - free the slot *)
      Int.decr active_timers;
      free_slot idx
    end
  );

  (* Return callback IDs with repeat flag *)
  List.map !expired ~f:(fun (cb_id, _, repeat_ns_boxed) ->
    (cb_id, Int64.(repeat_ns_boxed > 0L))
  )

let next_deadline () =
  let earliest = ref Int64.max_value in

  (* Check wheel1 *)
  for i = 0 to wheel1_size - 1 do
    let rec check idx =
      if idx >= 0 then begin
        let slot = timer_slots.(idx) in
        let deadline_boxed = Int64_u.to_int64 slot.deadline_ns in
        if slot.callback_id >= 0 && Int64.(deadline_boxed < !earliest) then
          earliest := deadline_boxed;
        check slot.next
      end
    in
    check wheel1.(i)
  done;

  (* Check wheel2 *)
  for i = 0 to wheel2_size - 1 do
    let rec check idx =
      if idx >= 0 then begin
        let slot = timer_slots.(idx) in
        let deadline_boxed = Int64_u.to_int64 slot.deadline_ns in
        if slot.callback_id >= 0 && Int64.(deadline_boxed < !earliest) then
          earliest := deadline_boxed;
        check slot.next
      end
    in
    check wheel2.(i)
  done;

  (* Check overflow *)
  let rec check_overflow idx =
    if idx >= 0 then begin
      let slot = timer_slots.(idx) in
      let deadline_boxed = Int64_u.to_int64 slot.deadline_ns in
      if slot.callback_id >= 0 && Int64.(deadline_boxed < !earliest) then
        earliest := deadline_boxed;
      check_overflow slot.next
    end
  in
  check_overflow !overflow_head;

  if Int64.(!earliest = max_value) then None
  else Some !earliest

let[@zero_alloc] has_pending () = !active_timers > 0

let set_current_time (ns : Int64.t) =
  current_time_ns := ns;
  last_tick_ns := ns

let[@zero_alloc] get_callback_id timer_id =
  let idx = timer_id lsr 16 in
  if idx >= 0 && idx < max_timers then
    timer_slots.(idx).callback_id
  else
    -1
