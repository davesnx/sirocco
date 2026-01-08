(** Callback Registry - Maps callback IDs to JS callbacks

    Pre-allocated storage for JavaScript callbacks that need to be
    invoked from the event loop. Handles GC protection automatically.

    OxCaml features used:
    - [@zero_alloc] on lookup and count functions
    - is_valid for zero-alloc existence check
*)

type callback_entry = {
  mutable js_callback : JSC.Object.t;
  mutable js_ctx : JSC.Context.t;
  mutable in_use : bool;
  mutable generation : int;
}

let max_callbacks = 8192

(* Pre-allocated callback storage *)
(* Dummy values for uninitialized entries - these are never dereferenced *)
external unsafe_null_ctx : unit -> JSC.Context.t = "%identity"
external unsafe_null_obj : unit -> JSC.Object.t = "%identity"

let callbacks : callback_entry array =
  Array.init max_callbacks ~f:(fun _ -> {
    js_callback = unsafe_null_obj ();
    js_ctx = unsafe_null_ctx ();
    in_use = false;
    generation = 0;
  })

(* Free list *)
let free_head = ref 0
let free_count = ref max_callbacks

let () =
  (* Initialize free list - we'll use generation field as next pointer during free *)
  for i = 0 to max_callbacks - 2 do
    callbacks.(i).generation <- i + 1
  done;
  callbacks.(max_callbacks - 1).generation <- -1

let register ~ctx ~callback =
  if !free_count = 0 then -1
  else begin
    let idx = !free_head in
    let entry = callbacks.(idx) in
    free_head := entry.generation;
    Int.decr free_count;

    (* Protect from GC *)
    JSC.Value.protect ctx callback;

    entry.js_callback <- callback;
    entry.js_ctx <- ctx;
    entry.in_use <- true;
    entry.generation <- entry.generation + max_callbacks; (* Increment generation *)

    (* Return ID that encodes both index and generation for safety *)
    (idx lsl 16) lor ((entry.generation / max_callbacks) land 0xFFFF)
  end

let unregister callback_id =
  let idx = callback_id lsr 16 in
  let gen = callback_id land 0xFFFF in
  if idx >= 0 && idx < max_callbacks then begin
    let entry = callbacks.(idx) in
    let current_gen = (entry.generation / max_callbacks) land 0xFFFF in
    if entry.in_use && current_gen = gen then begin
      (* Unprotect from GC *)
      JSC.Value.unprotect entry.js_ctx entry.js_callback;

      entry.in_use <- false;
      entry.js_callback <- unsafe_null_obj ();
      entry.js_ctx <- unsafe_null_ctx ();

      (* Add to free list *)
      entry.generation <- !free_head;
      free_head := idx;
      Int.incr free_count;
      true
    end else false
  end else false

let[@zero_alloc] is_valid callback_id =
  let idx = callback_id lsr 16 in
  let gen = callback_id land 0xFFFF in
  if idx >= 0 && idx < max_callbacks then begin
    let entry = callbacks.(idx) in
    let current_gen = (entry.generation / max_callbacks) land 0xFFFF in
    entry.in_use && current_gen = gen
  end else false

let[@zero_alloc] get_ctx_unsafe callback_id =
  let idx = callback_id lsr 16 in
  callbacks.(idx).js_ctx

let[@zero_alloc] get_callback_unsafe callback_id =
  let idx = callback_id lsr 16 in
  callbacks.(idx).js_callback

(* Original API for compatibility - allocates Some/None *)
let get callback_id =
  let idx = callback_id lsr 16 in
  let gen = callback_id land 0xFFFF in
  if idx >= 0 && idx < max_callbacks then begin
    let entry = callbacks.(idx) in
    let current_gen = (entry.generation / max_callbacks) land 0xFFFF in
    if entry.in_use && current_gen = gen then
      Some (entry.js_ctx, entry.js_callback)
    else
      None
  end else None

let invoke callback_id =
  if is_valid callback_id then begin
    let ctx = get_ctx_unsafe callback_id in
    let callback = get_callback_unsafe callback_id in
    match JSC.Object.call_as_function ctx callback [||] with
    | Ok _ -> ()
    | Error exn_value ->
        let exn = JSC.Exception.of_js_value ctx exn_value in
        Stdio.eprintf "Uncaught exception in callback: %s\n%!"
          (JSC.Exception.to_string exn)
  end

let invoke_and_unregister callback_id =
  invoke callback_id;
  ignore (unregister callback_id : bool)

let[@zero_alloc] count () = max_callbacks - !free_count
