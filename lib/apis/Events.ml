type listener = { callback : JSC.Object.t; once : bool }

let make_event_emitter ctx =
  let obj = JSC.Object.make ctx in
  let listeners = Hashtbl.create (module String) in
  let get_listeners event =
    match Hashtbl.find listeners event with Some l -> l | None -> []
  in
  let on_fn =
    JSC.Object.make_function_with_callback ctx (Some "on") (fun ctx args ->
        if Array.length args >= 2 then (
          let event = JSC.Value.to_string ctx args.(0) in
          let callback = args.(1) in
          JSC.Value.protect ctx callback;
          let current = get_listeners event in
          Hashtbl.set listeners ~key:event
            ~data:(current @ [ { callback; once = false } ]));
        obj)
  in
  let once_fn =
    JSC.Object.make_function_with_callback ctx (Some "once") (fun ctx args ->
        if Array.length args >= 2 then (
          let event = JSC.Value.to_string ctx args.(0) in
          let callback = args.(1) in
          JSC.Value.protect ctx callback;
          let current = get_listeners event in
          Hashtbl.set listeners ~key:event
            ~data:(current @ [ { callback; once = true } ]));
        obj)
  in
  let off_fn =
    JSC.Object.make_function_with_callback ctx (Some "off") (fun ctx args ->
        (if Array.length args >= 2 then
           let event = JSC.Value.to_string ctx args.(0) in
           let callback = args.(1) in
           let current = get_listeners event in
           let filtered =
             List.filter current ~f:(fun l ->
                 if Nativeint.equal l.callback callback then (
                   JSC.Value.unprotect ctx l.callback;
                   false)
                 else true)
           in
           Hashtbl.set listeners ~key:event ~data:filtered);
        obj)
  in
  let emit_fn =
    JSC.Object.make_function_with_callback ctx (Some "emit") (fun ctx args ->
        if Array.length args >= 1 then (
          let event = JSC.Value.to_string ctx args.(0) in
          let emit_args =
            if Array.length args > 1 then
              Array.sub args ~pos:1 ~len:(Array.length args - 1)
            else [||]
          in
          let current = get_listeners event in
          let remaining =
            List.filter_map current ~f:(fun l ->
                let _ = JSC.Object.call_as_function ctx l.callback emit_args in
                if l.once then (
                  JSC.Value.unprotect ctx l.callback;
                  None)
                else Some l)
          in
          Hashtbl.set listeners ~key:event ~data:remaining;
          JSC.Value.make_bool ctx (List.length current > 0))
        else JSC.Value.make_bool ctx false)
  in
  let remove_all_listeners_fn =
    JSC.Object.make_function_with_callback ctx (Some "removeAllListeners")
      (fun ctx args ->
        if Array.length args >= 1 then (
          let event = JSC.Value.to_string ctx args.(0) in
          let current = get_listeners event in
          List.iter current ~f:(fun l -> JSC.Value.unprotect ctx l.callback);
          Hashtbl.remove listeners event)
        else (
          Hashtbl.iter_keys listeners ~f:(fun event ->
              let current = get_listeners event in
              List.iter current ~f:(fun l -> JSC.Value.unprotect ctx l.callback));
          Hashtbl.clear listeners);
        obj)
  in
  let listeners_fn =
    JSC.Object.make_function_with_callback ctx (Some "listeners")
      (fun ctx args ->
        if Array.length args >= 1 then
          let event = JSC.Value.to_string ctx args.(0) in
          let current = get_listeners event in
          let callbacks = List.map current ~f:(fun l -> l.callback) in
          JSC.Object.make_array ctx (Array.of_list callbacks)
        else JSC.Object.make_array ctx [||])
  in
  let listener_count_fn =
    JSC.Object.make_function_with_callback ctx (Some "listenerCount")
      (fun ctx args ->
        if Array.length args >= 1 then
          let event = JSC.Value.to_string ctx args.(0) in
          let current = get_listeners event in
          JSC.Value.make_number ctx (Float.of_int (List.length current))
        else JSC.Value.make_number ctx 0.0)
  in
  let event_names_fn =
    JSC.Object.make_function_with_callback ctx (Some "eventNames")
      (fun ctx _args ->
        let names =
          Hashtbl.keys listeners
          |> List.filter ~f:(fun k -> List.length (get_listeners k) > 0)
          |> List.map ~f:(fun k -> JSC.Value.make_string ctx k)
        in
        JSC.Object.make_array ctx (Array.of_list names))
  in
  JSC.Object.set_property ctx obj "on" on_fn;
  JSC.Object.set_property ctx obj "addListener" on_fn;
  JSC.Object.set_property ctx obj "once" once_fn;
  JSC.Object.set_property ctx obj "off" off_fn;
  JSC.Object.set_property ctx obj "removeListener" off_fn;
  JSC.Object.set_property ctx obj "emit" emit_fn;
  JSC.Object.set_property ctx obj "removeAllListeners" remove_all_listeners_fn;
  JSC.Object.set_property ctx obj "listeners" listeners_fn;
  JSC.Object.set_property ctx obj "listenerCount" listener_count_fn;
  JSC.Object.set_property ctx obj "eventNames" event_names_fn;
  obj

let register ctx =
  let global = JSC.Context.global_object ctx in
  let event_emitter_ctor =
    JSC.Object.make_function_with_callback ctx (Some "EventEmitter")
      (fun ctx _args -> make_event_emitter ctx)
  in
  JSC.Object.set_property ctx global "EventEmitter" event_emitter_ctor
