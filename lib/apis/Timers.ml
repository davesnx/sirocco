let set_timeout_callback ctx args =
  if Array.length args < 1 then JSC.Value.make_undefined ctx
  else
    let callback = args.(0) in
    let delay =
      if Array.length args >= 2 then
        Int.of_float (JSC.Value.to_number ctx args.(1))
      else 0
    in
    let timer_id = Event_loop.set_timeout ~ctx ~callback ~delay in
    JSC.Value.make_number ctx (Float.of_int timer_id)

let set_interval_callback ctx args =
  if Array.length args < 1 then JSC.Value.make_undefined ctx
  else
    let callback = args.(0) in
    let delay =
      if Array.length args >= 2 then
        Int.of_float (JSC.Value.to_number ctx args.(1))
      else 0
    in
    let timer_id = Event_loop.set_interval ~ctx ~callback ~delay in
    JSC.Value.make_number ctx (Float.of_int timer_id)

let clear_timeout_callback ctx args =
  (if Array.length args >= 1 then
     let timer_id = Int.of_float (JSC.Value.to_number ctx args.(0)) in
     Event_loop.clear_timer timer_id);
  JSC.Value.make_undefined ctx

let clear_interval_callback = clear_timeout_callback

let register ctx =
  let global = JSC.Context.global_object ctx in
  let set_timeout_fn =
    JSC.Object.make_function_with_callback ctx (Some "setTimeout")
      set_timeout_callback
  in
  let set_interval_fn =
    JSC.Object.make_function_with_callback ctx (Some "setInterval")
      set_interval_callback
  in
  let clear_timeout_fn =
    JSC.Object.make_function_with_callback ctx (Some "clearTimeout")
      clear_timeout_callback
  in
  let clear_interval_fn =
    JSC.Object.make_function_with_callback ctx (Some "clearInterval")
      clear_interval_callback
  in
  JSC.Object.set_property ctx global "setTimeout" set_timeout_fn;
  JSC.Object.set_property ctx global "setInterval" set_interval_fn;
  JSC.Object.set_property ctx global "clearTimeout" clear_timeout_fn;
  JSC.Object.set_property ctx global "clearInterval" clear_interval_fn
