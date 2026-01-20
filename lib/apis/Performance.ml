let start_time_ns = Event_loop.get_monotonic_time_ns ()

let now_callback ctx _args =
  let current_ns = Event_loop.get_monotonic_time_ns () in
  let elapsed_ns = Int64.(current_ns - start_time_ns) in
  let elapsed_ms = Int64.to_float elapsed_ns /. 1_000_000.0 in
  JSC.Value.make_number ctx elapsed_ms

let register ctx =
  let global = JSC.Context.global_object ctx in
  let performance = JSC.Object.make ctx in
  let now_fn =
    JSC.Object.make_function_with_callback ctx (Some "now") now_callback
  in
  JSC.Object.set_property ctx performance "now" now_fn;
  JSC.Object.set_property ctx global "performance" performance
