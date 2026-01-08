let list_dir path =
  let handle = Unix.opendir path in
  let entries = ref [] in
  (try
    while true do
      let entry = Unix.readdir handle in
      if not (String.equal entry "." || String.equal entry "..") then
        entries := entry :: !entries
    done
  with End_of_file -> ());
  Unix.closedir handle;
  !entries

let call_callback ctx callback args =
  match JSC.Object.call_as_function ctx callback args with
  | Ok _ -> ()
  | Error exn_value ->
      let exn = JSC.Exception.of_js_value ctx exn_value in
      Stdio.eprintf "Uncaught exception in callback: %s\n%!"
        (JSC.Exception.to_string exn)

let make_error ctx code msg =
  let err_obj = JSC.Object.make ctx in
  JSC.Object.set_property ctx err_obj "code" (JSC.Value.make_string ctx code);
  JSC.Object.set_property ctx err_obj "message" (JSC.Value.make_string ctx msg);
  err_obj

let make_stats ctx (stat : Unix.stats) =
  let obj = JSC.Object.make ctx in
  let is_file = match stat.st_kind with Unix.S_REG -> true | _ -> false in
  let is_dir = match stat.st_kind with Unix.S_DIR -> true | _ -> false in
  let is_symlink = match stat.st_kind with Unix.S_LNK -> true | _ -> false in
  JSC.Object.set_property ctx obj "dev"
    (JSC.Value.make_number ctx (Float.of_int stat.st_dev));
  JSC.Object.set_property ctx obj "mode"
    (JSC.Value.make_number ctx (Float.of_int stat.st_perm));
  JSC.Object.set_property ctx obj "nlink"
    (JSC.Value.make_number ctx (Float.of_int stat.st_nlink));
  JSC.Object.set_property ctx obj "uid"
    (JSC.Value.make_number ctx (Float.of_int stat.st_uid));
  JSC.Object.set_property ctx obj "gid"
    (JSC.Value.make_number ctx (Float.of_int stat.st_gid));
  JSC.Object.set_property ctx obj "rdev"
    (JSC.Value.make_number ctx (Float.of_int stat.st_rdev));
  JSC.Object.set_property ctx obj "ino"
    (JSC.Value.make_number ctx (Float.of_int stat.st_ino));
  JSC.Object.set_property ctx obj "size"
    (JSC.Value.make_number ctx (Float.of_int stat.st_size));
  JSC.Object.set_property ctx obj "blksize"
    (JSC.Value.make_number ctx 4096.0);  (* Unix doesn't expose this *)
  JSC.Object.set_property ctx obj "blocks"
    (JSC.Value.make_number ctx (Float.of_int (stat.st_size / 512)));
  let is_file_fn =
    JSC.Object.make_function_with_callback ctx (Some "isFile")
      (fun _ctx _args -> JSC.Value.make_bool _ctx is_file)
  in
  let is_dir_fn =
    JSC.Object.make_function_with_callback ctx (Some "isDirectory")
      (fun _ctx _args -> JSC.Value.make_bool _ctx is_dir)
  in
  let is_symlink_fn =
    JSC.Object.make_function_with_callback ctx (Some "isSymbolicLink")
      (fun _ctx _args -> JSC.Value.make_bool _ctx is_symlink)
  in
  JSC.Object.set_property ctx obj "isFile" is_file_fn;
  JSC.Object.set_property ctx obj "isDirectory" is_dir_fn;
  JSC.Object.set_property ctx obj "isSymbolicLink" is_symlink_fn;
  obj

let throw_error ctx code message =
  let escaped_msg =
    message
    |> Base.String.substr_replace_all ~pattern:"\\" ~with_:"\\\\"
    |> Base.String.substr_replace_all ~pattern:"'" ~with_:"\\'"
  in
  let script =
    Printf.sprintf
      "(function() { const e = new Error('%s'); e.code = '%s'; throw e; })()"
      escaped_msg code
  in
  ignore (JSC.eval_exn ctx script)


let read_file_sync ctx args =
  if Array.length args < 1 then JSC.Value.make_undefined ctx
  else
    let path = JSC.Value.to_string ctx args.(0) in
    try
      let content = Stdio.In_channel.read_all path in
      JSC.Value.make_string ctx content
    with
    | Sys_error _msg ->
        let error_msg = Printf.sprintf "ENOENT: no such file or directory, open '%s'" path in
        throw_error ctx "ENOENT" error_msg;
        JSC.Value.make_undefined ctx

let write_file_sync ctx args =
  if Array.length args < 2 then JSC.Value.make_undefined ctx
  else
    let path = JSC.Value.to_string ctx args.(0) in
    let data = JSC.Value.to_string ctx args.(1) in
    try
      Stdio.Out_channel.write_all path ~data;
      JSC.Value.make_undefined ctx
    with _ ->
      JSC.Value.make_undefined ctx

let stat_sync ctx args =
  if Array.length args < 1 then JSC.Value.make_undefined ctx
  else
    let path = JSC.Value.to_string ctx args.(0) in
    try
      let stat = Unix.stat path in
      make_stats ctx stat
    with Unix.Unix_error (err, _, _) ->
      Stdio.eprintf "statSync error: %s\n%!" (Unix.error_message err);
      JSC.Value.make_undefined ctx

let lstat_sync ctx args =
  if Array.length args < 1 then JSC.Value.make_undefined ctx
  else
    let path = JSC.Value.to_string ctx args.(0) in
    try
      let stat = Unix.lstat path in
      make_stats ctx stat
    with _ ->
      JSC.Value.make_undefined ctx

let mkdir_sync ctx args =
  if Array.length args < 1 then JSC.Value.make_undefined ctx
  else
    let path = JSC.Value.to_string ctx args.(0) in
    let mode =
      if Array.length args >= 2 then
        let opts = args.(1) in
        if JSC.Value.is_number ctx opts then
          Int.of_float (JSC.Value.to_number ctx opts)
        else if JSC.Value.is_object ctx opts then
          let mode_val = JSC.Object.get_property ctx opts "mode" in
          if JSC.Value.is_number ctx mode_val then
            Int.of_float (JSC.Value.to_number ctx mode_val)
          else 0o755
        else 0o755
      else 0o755
    in
    try
      Unix.mkdir path mode;
      JSC.Value.make_undefined ctx
    with _ ->
      JSC.Value.make_undefined ctx

let readdir_sync ctx args =
  if Array.length args < 1 then JSC.Object.make_array ctx [||]
  else
    let path = JSC.Value.to_string ctx args.(0) in
    try
      let entries = list_dir path in
      let js_entries =
        List.map entries ~f:(fun name -> JSC.Value.make_string ctx name)
        |> Array.of_list
      in
      JSC.Object.make_array ctx js_entries
    with _ ->
      JSC.Object.make_array ctx [||]

let unlink_sync ctx args =
  if Array.length args < 1 then JSC.Value.make_undefined ctx
  else
    let path = JSC.Value.to_string ctx args.(0) in
    (try Unix.unlink path with _ -> ());
    JSC.Value.make_undefined ctx

let rmdir_sync ctx args =
  if Array.length args < 1 then JSC.Value.make_undefined ctx
  else
    let path = JSC.Value.to_string ctx args.(0) in
    (try Unix.rmdir path with _ -> ());
    JSC.Value.make_undefined ctx

let rename_sync ctx args =
  if Array.length args < 2 then JSC.Value.make_undefined ctx
  else
    let old_path = JSC.Value.to_string ctx args.(0) in
    let new_path = JSC.Value.to_string ctx args.(1) in
    (try Unix.rename old_path new_path with _ -> ());
    JSC.Value.make_undefined ctx

let exists_sync ctx args =
  if Array.length args < 1 then JSC.Value.make_bool ctx false
  else
    let path = JSC.Value.to_string ctx args.(0) in
    JSC.Value.make_bool ctx (Stdlib.Sys.file_exists path)

let chmod_sync ctx args =
  if Array.length args < 2 then JSC.Value.make_undefined ctx
  else
    let path = JSC.Value.to_string ctx args.(0) in
    let mode = Int.of_float (JSC.Value.to_number ctx args.(1)) in
    (try Unix.chmod path mode with _ -> ());
    JSC.Value.make_undefined ctx

let copy_file_sync ctx args =
  if Array.length args < 2 then JSC.Value.make_undefined ctx
  else
    let src = JSC.Value.to_string ctx args.(0) in
    let dest = JSC.Value.to_string ctx args.(1) in
    try
      let content = Stdio.In_channel.read_all src in
      Stdio.Out_channel.write_all dest ~data:content;
      JSC.Value.make_undefined ctx
    with _ ->
      JSC.Value.make_undefined ctx

let append_file_sync ctx args =
  if Array.length args < 2 then JSC.Value.make_undefined ctx
  else
    let path = JSC.Value.to_string ctx args.(0) in
    let data = JSC.Value.to_string ctx args.(1) in
    try
      let fd = Unix.openfile path [Unix.O_WRONLY; Unix.O_CREAT; Unix.O_APPEND] 0o644 in
      let _ = Unix.write_substring fd data 0 (String.length data) in
      Unix.close fd;
      JSC.Value.make_undefined ctx
    with _ ->
      JSC.Value.make_undefined ctx

let realpath_sync ctx args =
  if Array.length args < 1 then JSC.Value.make_undefined ctx
  else
    let path = JSC.Value.to_string ctx args.(0) in
    try
      let resolved = Unix.realpath path in
      JSC.Value.make_string ctx resolved
    with _ ->
      JSC.Value.make_undefined ctx

let async_op ctx callback work_fn result_fn =
  JSC.Value.protect ctx callback;
  let result = ref None in
  let error = ref None in

  let work () =
    try result := Some (work_fn ())
    with exn -> error := Some (Exn.to_string exn)
  in

  let on_complete =
    JSC.Object.make_function_with_callback ctx None (fun ctx _args ->
      JSC.Value.unprotect ctx callback;
      match !error with
      | Some err_msg ->
          call_callback ctx callback [|
            make_error ctx "EIO" err_msg;
            JSC.Value.make_undefined ctx;
          |];
          JSC.Value.make_undefined ctx
      | None ->
          let result_val = result_fn ctx !result in
          call_callback ctx callback [|
            JSC.Value.make_null ctx;
            result_val;
          |];
          JSC.Value.make_undefined ctx
    )
  in

  ignore (Event_loop.submit_async ~ctx ~work ~on_complete : bool)

let read_file ctx args =
  if Array.length args < 2 then JSC.Value.make_undefined ctx
  else
    let path = JSC.Value.to_string ctx args.(0) in
    let callback = args.(1) in
    async_op ctx callback
      (fun () -> Stdio.In_channel.read_all path)
      (fun ctx result ->
        match result with
        | Some content -> JSC.Value.make_string ctx content
        | None -> JSC.Value.make_undefined ctx);
    JSC.Value.make_undefined ctx

let write_file ctx args =
  if Array.length args < 3 then JSC.Value.make_undefined ctx
  else
    let path = JSC.Value.to_string ctx args.(0) in
    let data = JSC.Value.to_string ctx args.(1) in
    let callback = args.(2) in
    async_op ctx callback
      (fun () -> Stdio.Out_channel.write_all path ~data)
      (fun ctx _ -> JSC.Value.make_undefined ctx);
    JSC.Value.make_undefined ctx

let stat ctx args =
  if Array.length args < 2 then JSC.Value.make_undefined ctx
  else
    let path = JSC.Value.to_string ctx args.(0) in
    let callback = args.(1) in
    async_op ctx callback
      (fun () -> Unix.stat path)
      (fun ctx result ->
        match result with
        | Some stat -> make_stats ctx stat
        | None -> JSC.Value.make_undefined ctx);
    JSC.Value.make_undefined ctx

let mkdir ctx args =
  if Array.length args < 2 then JSC.Value.make_undefined ctx
  else
    let path = JSC.Value.to_string ctx args.(0) in
    let callback_idx = Array.length args - 1 in
    let callback = args.(callback_idx) in
    let mode =
      if callback_idx >= 2 then
        let opts = args.(1) in
        if JSC.Value.is_number ctx opts then
          Int.of_float (JSC.Value.to_number ctx opts)
        else 0o755
      else 0o755
    in
    async_op ctx callback
      (fun () -> Unix.mkdir path mode)
      (fun ctx _ -> JSC.Value.make_undefined ctx);
    JSC.Value.make_undefined ctx

let readdir ctx args =
  if Array.length args < 2 then JSC.Value.make_undefined ctx
  else
    let path = JSC.Value.to_string ctx args.(0) in
    let callback = args.(Array.length args - 1) in
    async_op ctx callback
      (fun () -> list_dir path)
      (fun ctx result ->
        match result with
        | Some entries ->
            let js_entries =
              List.map entries ~f:(fun name -> JSC.Value.make_string ctx name)
              |> Array.of_list
            in
            JSC.Object.make_array ctx js_entries
        | None -> JSC.Object.make_array ctx [||]);
    JSC.Value.make_undefined ctx

let unlink ctx args =
  if Array.length args < 2 then JSC.Value.make_undefined ctx
  else
    let path = JSC.Value.to_string ctx args.(0) in
    let callback = args.(1) in
    async_op ctx callback
      (fun () -> Unix.unlink path)
      (fun ctx _ -> JSC.Value.make_undefined ctx);
    JSC.Value.make_undefined ctx

let rmdir ctx args =
  if Array.length args < 2 then JSC.Value.make_undefined ctx
  else
    let path = JSC.Value.to_string ctx args.(0) in
    let callback = args.(1) in
    async_op ctx callback
      (fun () -> Unix.rmdir path)
      (fun ctx _ -> JSC.Value.make_undefined ctx);
    JSC.Value.make_undefined ctx

let rename ctx args =
  if Array.length args < 3 then JSC.Value.make_undefined ctx
  else
    let old_path = JSC.Value.to_string ctx args.(0) in
    let new_path = JSC.Value.to_string ctx args.(1) in
    let callback = args.(2) in
    async_op ctx callback
      (fun () -> Unix.rename old_path new_path)
      (fun ctx _ -> JSC.Value.make_undefined ctx);
    JSC.Value.make_undefined ctx

let exists ctx args =
  if Array.length args < 2 then JSC.Value.make_undefined ctx
  else
    let path = JSC.Value.to_string ctx args.(0) in
    let callback = args.(1) in
    JSC.Value.protect ctx callback;
    let result = ref false in

    let work () =
      result := Stdlib.Sys.file_exists path
    in

    let on_complete =
      JSC.Object.make_function_with_callback ctx None (fun ctx _args ->
        JSC.Value.unprotect ctx callback;
        call_callback ctx callback [| JSC.Value.make_bool ctx !result |];
        JSC.Value.make_undefined ctx
      )
    in

    ignore (Event_loop.submit_async ~ctx ~work ~on_complete : bool);
    JSC.Value.make_undefined ctx

let chmod ctx args =
  if Array.length args < 3 then JSC.Value.make_undefined ctx
  else
    let path = JSC.Value.to_string ctx args.(0) in
    let mode = Int.of_float (JSC.Value.to_number ctx args.(1)) in
    let callback = args.(2) in
    async_op ctx callback
      (fun () -> Unix.chmod path mode)
      (fun ctx _ -> JSC.Value.make_undefined ctx);
    JSC.Value.make_undefined ctx

let copy_file ctx args =
  if Array.length args < 3 then JSC.Value.make_undefined ctx
  else
    let src = JSC.Value.to_string ctx args.(0) in
    let dest = JSC.Value.to_string ctx args.(1) in
    let callback = args.(Array.length args - 1) in
    async_op ctx callback
      (fun () ->
        let content = Stdio.In_channel.read_all src in
        Stdio.Out_channel.write_all dest ~data:content)
      (fun ctx _ -> JSC.Value.make_undefined ctx);
    JSC.Value.make_undefined ctx

module Promises = struct
  let promise_op ctx work_fn result_fn =
    Promise.make_safe ctx (fun resolve reject ->
      let result = ref None in
      let error = ref None in

      let work () =
        try result := Some (work_fn ())
        with exn -> error := Some (Exn.to_string exn)
      in

      let on_complete =
        JSC.Object.make_function_with_callback ctx None (fun ctx _args ->
          (match !error with
          | Some err_msg ->
              reject (make_error ctx "EIO" err_msg)
          | None ->
              resolve (result_fn ctx !result));
          JSC.Value.make_undefined ctx
        )
      in

      ignore (Event_loop.submit_async ~ctx ~work ~on_complete : bool)
    )

  let read_file ctx args =
    if Array.length args < 1 then
      Promise.rejected ctx
        (make_error ctx "ERR_INVALID_ARG" "path is required")
    else
      let path = JSC.Value.to_string ctx args.(0) in
      promise_op ctx
        (fun () -> Stdio.In_channel.read_all path)
        (fun ctx result ->
          match result with
          | Some content -> JSC.Value.make_string ctx content
          | None -> JSC.Value.make_undefined ctx)

  let write_file ctx args =
    if Array.length args < 2 then
      Promise.rejected ctx
        (make_error ctx "ERR_INVALID_ARG" "path and data are required")
    else
      let path = JSC.Value.to_string ctx args.(0) in
      let data = JSC.Value.to_string ctx args.(1) in
      promise_op ctx
        (fun () -> Stdio.Out_channel.write_all path ~data)
        (fun ctx _ -> JSC.Value.make_undefined ctx)

  let stat ctx args =
    if Array.length args < 1 then
      Promise.rejected ctx
        (make_error ctx "ERR_INVALID_ARG" "path is required")
    else
      let path = JSC.Value.to_string ctx args.(0) in
      promise_op ctx
        (fun () -> Unix.stat path)
        (fun ctx result ->
          match result with
          | Some stat -> make_stats ctx stat
          | None -> JSC.Value.make_undefined ctx)

  let mkdir ctx args =
    if Array.length args < 1 then
      Promise.rejected ctx
        (make_error ctx "ERR_INVALID_ARG" "path is required")
    else
      let path = JSC.Value.to_string ctx args.(0) in
      let mode =
        if Array.length args >= 2 then
          let opts = args.(1) in
          if JSC.Value.is_number ctx opts then
            Int.of_float (JSC.Value.to_number ctx opts)
          else if JSC.Value.is_object ctx opts then
            let mode_val = JSC.Object.get_property ctx opts "mode" in
            if JSC.Value.is_number ctx mode_val then
              Int.of_float (JSC.Value.to_number ctx mode_val)
            else 0o755
          else 0o755
        else 0o755
      in
      promise_op ctx
        (fun () -> Unix.mkdir path mode)
        (fun ctx _ -> JSC.Value.make_undefined ctx)

  let readdir ctx args =
    if Array.length args < 1 then
      Promise.rejected ctx
        (make_error ctx "ERR_INVALID_ARG" "path is required")
    else
      let path = JSC.Value.to_string ctx args.(0) in
      promise_op ctx
        (fun () -> list_dir path)
        (fun ctx result ->
          match result with
          | Some entries ->
              let js_entries =
                List.map entries ~f:(fun name -> JSC.Value.make_string ctx name)
                |> Array.of_list
              in
              JSC.Object.make_array ctx js_entries
          | None -> JSC.Object.make_array ctx [||])

  let unlink ctx args =
    if Array.length args < 1 then
      Promise.rejected ctx
        (make_error ctx "ERR_INVALID_ARG" "path is required")
    else
      let path = JSC.Value.to_string ctx args.(0) in
      promise_op ctx
        (fun () -> Unix.unlink path)
        (fun ctx _ -> JSC.Value.make_undefined ctx)

  let rmdir ctx args =
    if Array.length args < 1 then
      Promise.rejected ctx
        (make_error ctx "ERR_INVALID_ARG" "path is required")
    else
      let path = JSC.Value.to_string ctx args.(0) in
      promise_op ctx
        (fun () -> Unix.rmdir path)
        (fun ctx _ -> JSC.Value.make_undefined ctx)

  let rename ctx args =
    if Array.length args < 2 then
      Promise.rejected ctx
        (make_error ctx "ERR_INVALID_ARG" "old path and new path are required")
    else
      let old_path = JSC.Value.to_string ctx args.(0) in
      let new_path = JSC.Value.to_string ctx args.(1) in
      promise_op ctx
        (fun () -> Unix.rename old_path new_path)
        (fun ctx _ -> JSC.Value.make_undefined ctx)

  let copy_file ctx args =
    if Array.length args < 2 then
      Promise.rejected ctx
        (make_error ctx "ERR_INVALID_ARG" "src and dest are required")
    else
      let src = JSC.Value.to_string ctx args.(0) in
      let dest = JSC.Value.to_string ctx args.(1) in
      promise_op ctx
        (fun () ->
          let content = Stdio.In_channel.read_all src in
          Stdio.Out_channel.write_all dest ~data:content)
        (fun ctx _ -> JSC.Value.make_undefined ctx)

  let chmod ctx args =
    if Array.length args < 2 then
      Promise.rejected ctx
        (make_error ctx "ERR_INVALID_ARG" "path and mode are required")
    else
      let path = JSC.Value.to_string ctx args.(0) in
      let mode = Int.of_float (JSC.Value.to_number ctx args.(1)) in
      promise_op ctx
        (fun () -> Unix.chmod path mode)
        (fun ctx _ -> JSC.Value.make_undefined ctx)

  let register ctx fs =
    let make_fn name callback =
      JSC.Object.make_function_with_callback ctx (Some name) callback
    in
    let promises = JSC.Object.make ctx in
    JSC.Object.set_property ctx promises "readFile"
      (make_fn "readFile" read_file);
    JSC.Object.set_property ctx promises "writeFile"
      (make_fn "writeFile" write_file);
    JSC.Object.set_property ctx promises "stat" (make_fn "stat" stat);
    JSC.Object.set_property ctx promises "mkdir" (make_fn "mkdir" mkdir);
    JSC.Object.set_property ctx promises "readdir" (make_fn "readdir" readdir);
    JSC.Object.set_property ctx promises "unlink" (make_fn "unlink" unlink);
    JSC.Object.set_property ctx promises "rmdir" (make_fn "rmdir" rmdir);
    JSC.Object.set_property ctx promises "rename" (make_fn "rename" rename);
    JSC.Object.set_property ctx promises "copyFile"
      (make_fn "copyFile" copy_file);
    JSC.Object.set_property ctx promises "chmod" (make_fn "chmod" chmod);
    JSC.Object.set_property ctx fs "promises" promises
end

module Watcher_state = struct
  type t = {
    watcher : File_watcher.t;
    fd : int;
    path : string; [@warning "-69"]
    mutable on_change : (JSC.Context.t * JSC.Object.t) option;
    mutable on_error : (JSC.Context.t * JSC.Object.t) option;
    mutable on_close : (JSC.Context.t * JSC.Object.t) option;
    mutable closed : bool;
  }

  let watchers : (int, t) Hashtbl.t = Hashtbl.create (module Int)

  let create watcher path =
    let fd = File_watcher.fd watcher in
    let state = {
      watcher;
      fd;
      path;
      on_change = None;
      on_error = None;
      on_close = None;
      closed = false;
    } in
    Hashtbl.set watchers ~key:fd ~data:state;
    state

  let find_by_fd fd = Hashtbl.find watchers fd

  let remove fd =
    match Hashtbl.find watchers fd with
    | Some state ->
        (match state.on_change with
         | Some (ctx, cb) -> JSC.Value.unprotect ctx cb
         | None -> ());
        (match state.on_error with
         | Some (ctx, cb) -> JSC.Value.unprotect ctx cb
         | None -> ());
        (match state.on_close with
         | Some (ctx, cb) -> JSC.Value.unprotect ctx cb
         | None -> ());
        Hashtbl.remove watchers fd
    | None -> ()

  let _iter f = Hashtbl.iter watchers ~f:(fun state -> f state)
end

let process_watcher_io_events events =
  Array.iter events ~f:(fun event ->
    let fd = event.Io_backend.fd in
    match Watcher_state.find_by_fd fd with
    | Some state when not state.closed ->
        if event.readable then begin
          let events = File_watcher.read_events state.watcher in
          List.iter events ~f:(fun ev ->
            match state.on_change with
            | Some (ctx, callback) ->
                let filename = match ev.filename with
                  | Some name -> JSC.Value.make_string ctx name
                  | None -> JSC.Value.make_null ctx
                in
                call_callback ctx callback [|
                  JSC.Value.make_string ctx ev.event_type;
                  filename;
                |]
            | None -> ()
          )
        end;
        if event.error then begin
          state.closed <- true;
          let backend = Lazy.force Event_loop.io_backend in
          Io_backend.remove backend ~fd;
          Event_loop.decr_pending_io ();
          File_watcher.close state.watcher;
          (match state.on_error with
           | Some (ctx, cb) ->
               let err = make_error ctx "ENOENT" "Watch target was deleted" in
               call_callback ctx cb [| err |]
           | None -> ());
          Watcher_state.remove fd
        end
    | _ -> ()
  )

let watch ctx args =
  Event_loop.init ();

  if Array.length args < 1 then
    JSC.Value.make_undefined ctx
  else begin
    let path = JSC.Value.to_string ctx args.(0) in

    let listener =
      if Array.length args >= 2 && JSC.Object.is_function ctx args.(1) then
        Some args.(1)
      else if Array.length args >= 3 && JSC.Object.is_function ctx args.(2) then
        Some args.(2)
      else None
    in

    try
      let watcher = File_watcher.create path in
      let state = Watcher_state.create watcher path in

      (match listener with
       | Some cb ->
           JSC.Value.protect ctx cb;
           state.on_change <- Some (ctx, cb)
       | None -> ());

      let backend = Lazy.force Event_loop.io_backend in
      Io_backend.add backend ~fd:state.fd Io_backend.Read;
      Event_loop.incr_pending_io ();

      let obj = JSC.Object.make ctx in

      let on_fn = JSC.Object.make_function_with_callback ctx (Some "on")
        (fun ctx args ->
          if Array.length args >= 2 then begin
            let event = JSC.Value.to_string ctx args.(0) in
            let callback = args.(1) in
            JSC.Value.protect ctx callback;
            match event with
            | "change" -> state.on_change <- Some (ctx, callback)
            | "error" -> state.on_error <- Some (ctx, callback)
            | "close" -> state.on_close <- Some (ctx, callback)
            | _ -> JSC.Value.unprotect ctx callback
          end;
          obj)
      in

      (* watcher.close() *)
      let close_fn = JSC.Object.make_function_with_callback ctx (Some "close")
        (fun _ctx _args ->
          if not state.closed then begin
            state.closed <- true;
            let backend = Lazy.force Event_loop.io_backend in
            Io_backend.remove backend ~fd:state.fd;
            Event_loop.decr_pending_io ();
            File_watcher.close state.watcher;
            (match state.on_close with
             | Some (ctx, cb) -> call_callback ctx cb [||]
             | None -> ());
            Watcher_state.remove state.fd
          end;
          JSC.Value.make_undefined ctx)
      in

      JSC.Object.set_property ctx obj "on" on_fn;
      JSC.Object.set_property ctx obj "close" close_fn;

      obj
    with Failure msg ->
      let err = make_error ctx "ENOENT" msg in
      (* Return a dummy watcher that emits error *)
      let obj = JSC.Object.make ctx in
      let on_fn = JSC.Object.make_function_with_callback ctx (Some "on")
        (fun ctx args ->
          if Array.length args >= 2 then begin
            let event = JSC.Value.to_string ctx args.(0) in
            let cb = args.(1) in
            if String.equal event "error" then
              call_callback ctx cb [| err |]
          end;
          obj)
      in
      JSC.Object.set_property ctx obj "on" on_fn;
      JSC.Object.set_property ctx obj "close"
        (JSC.Object.make_function_with_callback ctx (Some "close")
          (fun _ctx _args -> JSC.Value.make_undefined ctx));
      obj
  end

let register ctx =
  let global = JSC.Context.global_object ctx in
  let fs = JSC.Object.make ctx in
  let make_fn name callback =
    JSC.Object.make_function_with_callback ctx (Some name) callback
  in
  JSC.Object.set_property ctx fs "readFile" (make_fn "readFile" read_file);
  JSC.Object.set_property ctx fs "readFileSync"
    (make_fn "readFileSync" read_file_sync);
  JSC.Object.set_property ctx fs "writeFile" (make_fn "writeFile" write_file);
  JSC.Object.set_property ctx fs "writeFileSync"
    (make_fn "writeFileSync" write_file_sync);
  JSC.Object.set_property ctx fs "stat" (make_fn "stat" stat);
  JSC.Object.set_property ctx fs "statSync" (make_fn "statSync" stat_sync);
  JSC.Object.set_property ctx fs "lstatSync" (make_fn "lstatSync" lstat_sync);
  JSC.Object.set_property ctx fs "mkdir" (make_fn "mkdir" mkdir);
  JSC.Object.set_property ctx fs "mkdirSync" (make_fn "mkdirSync" mkdir_sync);
  JSC.Object.set_property ctx fs "readdir" (make_fn "readdir" readdir);
  JSC.Object.set_property ctx fs "readdirSync"
    (make_fn "readdirSync" readdir_sync);
  JSC.Object.set_property ctx fs "unlink" (make_fn "unlink" unlink);
  JSC.Object.set_property ctx fs "unlinkSync" (make_fn "unlinkSync" unlink_sync);
  JSC.Object.set_property ctx fs "rmdir" (make_fn "rmdir" rmdir);
  JSC.Object.set_property ctx fs "rmdirSync" (make_fn "rmdirSync" rmdir_sync);
  JSC.Object.set_property ctx fs "rename" (make_fn "rename" rename);
  JSC.Object.set_property ctx fs "renameSync" (make_fn "renameSync" rename_sync);
  JSC.Object.set_property ctx fs "existsSync" (make_fn "existsSync" exists_sync);
  JSC.Object.set_property ctx fs "exists" (make_fn "exists" exists);
  JSC.Object.set_property ctx fs "chmod" (make_fn "chmod" chmod);
  JSC.Object.set_property ctx fs "chmodSync" (make_fn "chmodSync" chmod_sync);
  JSC.Object.set_property ctx fs "copyFile" (make_fn "copyFile" copy_file);
  JSC.Object.set_property ctx fs "copyFileSync"
    (make_fn "copyFileSync" copy_file_sync);
  JSC.Object.set_property ctx fs "appendFileSync"
    (make_fn "appendFileSync" append_file_sync);
  JSC.Object.set_property ctx fs "realpathSync"
    (make_fn "realpathSync" realpath_sync);
  JSC.Object.set_property ctx fs "watch" (make_fn "watch" watch);
  JSC.Object.set_property ctx global "fs" fs;
  JSC.Object.set_property ctx global "readFile" (make_fn "readFile" read_file);
  JSC.Object.set_property ctx global "writeFile"
    (make_fn "writeFile" write_file);
  JSC.Object.set_property ctx global "readFileSync"
    (make_fn "readFileSync" read_file_sync);
  JSC.Object.set_property ctx global "writeFileSync"
    (make_fn "writeFileSync" write_file_sync);
  Promises.register ctx fs
