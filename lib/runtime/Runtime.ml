type t = { ctx : JSC.Context.t }

let create () =
  Event_loop.init ();
  let ctx = JSC.Context.create () in
  { ctx }

let eval runtime script = JSC.eval runtime.ctx script
let eval_exn runtime script = JSC.eval_exn runtime.ctx script

let eval_file runtime path =
  let script = Stdio.In_channel.read_all path in
  eval runtime script

let eval_file_exn runtime path =
  let script = Stdio.In_channel.read_all path in
  eval_exn runtime script

let run_loop () = Event_loop.run ()
let release runtime = JSC.Context.release runtime.ctx
let context runtime = runtime.ctx

let run_file runtime path =
  match eval_file runtime path with
  | Ok _ ->
      run_loop ();
      release runtime
  | Error exn ->
      release runtime;
      raise (JSC.Js_exception exn)
