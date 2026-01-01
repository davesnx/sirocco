let loop = Luv.Loop.default ()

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

let make_stats ctx (stat : Luv.File.Stat.t) =
  let obj = JSC.Object.make ctx in
  let dev = Unsigned.UInt64.to_int stat.dev in
  let nlink = Unsigned.UInt64.to_int stat.nlink in
  let uid = Unsigned.UInt64.to_int stat.uid in
  let gid = Unsigned.UInt64.to_int stat.gid in
  let rdev = Unsigned.UInt64.to_int stat.rdev in
  let ino = Unsigned.UInt64.to_int stat.ino in
  let size = Unsigned.UInt64.to_int stat.size in
  let blksize = Unsigned.UInt64.to_int stat.blksize in
  let blocks = Unsigned.UInt64.to_int stat.blocks in
  let is_file = Luv.File.Mode.test [ `IFREG ] stat.mode in
  let is_dir = Luv.File.Mode.test [ `IFDIR ] stat.mode in
  let is_symlink = Luv.File.Mode.test [ `IFLNK ] stat.mode in
  JSC.Object.set_property ctx obj "dev"
    (JSC.Value.make_number ctx (Float.of_int dev));
  JSC.Object.set_property ctx obj "mode" (JSC.Value.make_number ctx 0.0);
  JSC.Object.set_property ctx obj "nlink"
    (JSC.Value.make_number ctx (Float.of_int nlink));
  JSC.Object.set_property ctx obj "uid"
    (JSC.Value.make_number ctx (Float.of_int uid));
  JSC.Object.set_property ctx obj "gid"
    (JSC.Value.make_number ctx (Float.of_int gid));
  JSC.Object.set_property ctx obj "rdev"
    (JSC.Value.make_number ctx (Float.of_int rdev));
  JSC.Object.set_property ctx obj "ino"
    (JSC.Value.make_number ctx (Float.of_int ino));
  JSC.Object.set_property ctx obj "size"
    (JSC.Value.make_number ctx (Float.of_int size));
  JSC.Object.set_property ctx obj "blksize"
    (JSC.Value.make_number ctx (Float.of_int blksize));
  JSC.Object.set_property ctx obj "blocks"
    (JSC.Value.make_number ctx (Float.of_int blocks));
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
    match Luv.File.Sync.open_ path [ `RDONLY ] with
    | Error _err ->
        let msg = Printf.sprintf "ENOENT: no such file or directory, open '%s'" path in
        throw_error ctx "ENOENT" msg;
        JSC.Value.make_undefined ctx
    | Ok file ->
        let rec read_all acc =
          let buffer = Luv.Buffer.create 4096 in
          match Luv.File.Sync.read file [ buffer ] with
          | Error _ -> acc
          | Ok n when Unsigned.Size_t.to_int n = 0 -> acc
          | Ok n ->
              let data =
                Luv.Buffer.to_string
                  (Luv.Buffer.sub buffer ~offset:0
                     ~length:(Unsigned.Size_t.to_int n))
              in
              read_all (acc ^ data)
        in
        let content = read_all "" in
        let _ = Luv.File.Sync.close file in
        JSC.Value.make_string ctx content

let write_file_sync ctx args =
  if Array.length args < 2 then JSC.Value.make_undefined ctx
  else
    let path = JSC.Value.to_string ctx args.(0) in
    let data = JSC.Value.to_string ctx args.(1) in
    match
      Luv.File.Sync.open_
        ~mode:[ `IRUSR; `IWUSR; `IRGRP; `IROTH ]
        path
        [ `WRONLY; `CREAT; `TRUNC ]
    with
    | Error _ -> JSC.Value.make_undefined ctx
    | Ok file ->
        let buffer = Luv.Buffer.from_string data in
        let _ = Luv.File.Sync.write file [ buffer ] in
        let _ = Luv.File.Sync.close file in
        JSC.Value.make_undefined ctx

let read_file ctx args =
  if Array.length args < 2 then JSC.Value.make_undefined ctx
  else
    let path = JSC.Value.to_string ctx args.(0) in
    let callback = args.(1) in
    JSC.Value.protect ctx callback;
    Luv.File.open_ ~loop path [ `RDONLY ] (fun result ->
        match result with
        | Error err ->
            let err_msg = Luv.Error.strerror err in
            call_callback ctx callback
              [|
                JSC.Value.make_string ctx err_msg; JSC.Value.make_undefined ctx;
              |];
            JSC.Value.unprotect ctx callback
        | Ok file ->
            let buffer = Luv.Buffer.create 65536 in
            Luv.File.read ~loop file [ buffer ] (fun read_result ->
                match read_result with
                | Error err ->
                    let err_msg = Luv.Error.strerror err in
                    call_callback ctx callback
                      [|
                        JSC.Value.make_string ctx err_msg;
                        JSC.Value.make_undefined ctx;
                      |];
                    Luv.File.close ~loop file (fun _ -> ());
                    JSC.Value.unprotect ctx callback
                | Ok n ->
                    let content =
                      Luv.Buffer.to_string
                        (Luv.Buffer.sub buffer ~offset:0
                           ~length:(Unsigned.Size_t.to_int n))
                    in
                    call_callback ctx callback
                      [|
                        JSC.Value.make_null ctx;
                        JSC.Value.make_string ctx content;
                      |];
                    Luv.File.close ~loop file (fun _ -> ());
                    JSC.Value.unprotect ctx callback));
    JSC.Value.make_undefined ctx

let write_file ctx args =
  if Array.length args < 3 then JSC.Value.make_undefined ctx
  else
    let path = JSC.Value.to_string ctx args.(0) in
    let data = JSC.Value.to_string ctx args.(1) in
    let callback = args.(2) in
    JSC.Value.protect ctx callback;
    Luv.File.open_ ~loop ~mode:[ `IRUSR; `IWUSR; `IRGRP; `IROTH ] path
      [ `WRONLY; `CREAT; `TRUNC ] (fun result ->
        match result with
        | Error err ->
            let err_msg = Luv.Error.strerror err in
            call_callback ctx callback [| JSC.Value.make_string ctx err_msg |];
            JSC.Value.unprotect ctx callback
        | Ok file ->
            let buffer = Luv.Buffer.from_string data in
            Luv.File.write ~loop file [ buffer ] (fun write_result ->
                match write_result with
                | Error err ->
                    let err_msg = Luv.Error.strerror err in
                    call_callback ctx callback
                      [| JSC.Value.make_string ctx err_msg |];
                    Luv.File.close ~loop file (fun _ -> ());
                    JSC.Value.unprotect ctx callback
                | Ok _ ->
                    call_callback ctx callback [| JSC.Value.make_null ctx |];
                    Luv.File.close ~loop file (fun _ -> ());
                    JSC.Value.unprotect ctx callback));
    JSC.Value.make_undefined ctx

let stat_sync ctx args =
  if Array.length args < 1 then JSC.Value.make_undefined ctx
  else
    let path = JSC.Value.to_string ctx args.(0) in
    match Luv.File.Sync.stat path with
    | Error err ->
        let _ =
          Stdio.eprintf "statSync error: %s\n%!" (Luv.Error.strerror err)
        in
        JSC.Value.make_undefined ctx
    | Ok stat -> make_stats ctx stat

let stat ctx args =
  if Array.length args < 2 then JSC.Value.make_undefined ctx
  else
    let path = JSC.Value.to_string ctx args.(0) in
    let callback = args.(1) in
    JSC.Value.protect ctx callback;
    Luv.File.stat ~loop path (fun result ->
        (match result with
        | Error err ->
            let err_msg = Luv.Error.strerror err in
            call_callback ctx callback
              [|
                make_error ctx "ENOENT" err_msg; JSC.Value.make_undefined ctx;
              |]
        | Ok stat_result ->
            call_callback ctx callback
              [| JSC.Value.make_null ctx; make_stats ctx stat_result |]);
        JSC.Value.unprotect ctx callback);
    JSC.Value.make_undefined ctx

let lstat_sync ctx args =
  if Array.length args < 1 then JSC.Value.make_undefined ctx
  else
    let path = JSC.Value.to_string ctx args.(0) in
    match Luv.File.Sync.lstat path with
    | Error _ -> JSC.Value.make_undefined ctx
    | Ok stat -> make_stats ctx stat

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
    match Luv.File.Sync.mkdir ~mode:[ `NUMERIC mode ] path with
    | Error _ -> JSC.Value.make_undefined ctx
    | Ok () -> JSC.Value.make_undefined ctx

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
    JSC.Value.protect ctx callback;
    Luv.File.mkdir ~loop
      ~mode:[ `NUMERIC mode ]
      path
      (fun result ->
        (match result with
        | Error err ->
            call_callback ctx callback
              [| make_error ctx "EEXIST" (Luv.Error.strerror err) |]
        | Ok () -> call_callback ctx callback [| JSC.Value.make_null ctx |]);
        JSC.Value.unprotect ctx callback);
    JSC.Value.make_undefined ctx

let readdir_sync ctx args =
  if Array.length args < 1 then JSC.Object.make_array ctx [||]
  else
    let path = JSC.Value.to_string ctx args.(0) in
    match Luv.File.Sync.opendir path with
    | Error _ -> JSC.Object.make_array ctx [||]
    | Ok dir ->
        let entries = ref [] in
        let rec read_entries () =
          match Luv.File.Sync.readdir dir with
          | Error _ -> ()
          | Ok arr ->
              if Array.length arr > 0 then (
                Array.iter arr ~f:(fun entry ->
                    entries := entry.name :: !entries);
                read_entries ())
        in
        read_entries ();
        let _ = Luv.File.Sync.closedir dir in
        let js_entries =
          List.rev !entries
          |> List.map ~f:(fun name -> JSC.Value.make_string ctx name)
          |> Array.of_list
        in
        JSC.Object.make_array ctx js_entries

let readdir ctx args =
  if Array.length args < 2 then JSC.Value.make_undefined ctx
  else
    let path = JSC.Value.to_string ctx args.(0) in
    let callback = args.(Array.length args - 1) in
    JSC.Value.protect ctx callback;
    Luv.File.opendir ~loop path (fun result ->
        match result with
        | Error err ->
            call_callback ctx callback
              [|
                make_error ctx "ENOENT" (Luv.Error.strerror err);
                JSC.Object.make_array ctx [||];
              |];
            JSC.Value.unprotect ctx callback
        | Ok dir ->
            Luv.File.readdir ~loop dir (fun read_result ->
                let entries =
                  match read_result with
                  | Error _ -> [||]
                  | Ok arr ->
                      Array.map arr ~f:(fun entry ->
                          JSC.Value.make_string ctx entry.name)
                in
                call_callback ctx callback
                  [|
                    JSC.Value.make_null ctx; JSC.Object.make_array ctx entries;
                  |];
                Luv.File.closedir ~loop dir (fun _ -> ());
                JSC.Value.unprotect ctx callback));
    JSC.Value.make_undefined ctx

let unlink_sync ctx args =
  if Array.length args < 1 then JSC.Value.make_undefined ctx
  else
    let path = JSC.Value.to_string ctx args.(0) in
    let _ = Luv.File.Sync.unlink path in
    JSC.Value.make_undefined ctx

let unlink ctx args =
  if Array.length args < 2 then JSC.Value.make_undefined ctx
  else
    let path = JSC.Value.to_string ctx args.(0) in
    let callback = args.(1) in
    JSC.Value.protect ctx callback;
    Luv.File.unlink ~loop path (fun result ->
        (match result with
        | Error err ->
            call_callback ctx callback
              [| make_error ctx "ENOENT" (Luv.Error.strerror err) |]
        | Ok () -> call_callback ctx callback [| JSC.Value.make_null ctx |]);
        JSC.Value.unprotect ctx callback);
    JSC.Value.make_undefined ctx

let rmdir_sync ctx args =
  if Array.length args < 1 then JSC.Value.make_undefined ctx
  else
    let path = JSC.Value.to_string ctx args.(0) in
    let _ = Luv.File.Sync.rmdir path in
    JSC.Value.make_undefined ctx

let rmdir ctx args =
  if Array.length args < 2 then JSC.Value.make_undefined ctx
  else
    let path = JSC.Value.to_string ctx args.(0) in
    let callback = args.(1) in
    JSC.Value.protect ctx callback;
    Luv.File.rmdir ~loop path (fun result ->
        (match result with
        | Error err ->
            call_callback ctx callback
              [| make_error ctx "ENOTEMPTY" (Luv.Error.strerror err) |]
        | Ok () -> call_callback ctx callback [| JSC.Value.make_null ctx |]);
        JSC.Value.unprotect ctx callback);
    JSC.Value.make_undefined ctx

let rename_sync ctx args =
  if Array.length args < 2 then JSC.Value.make_undefined ctx
  else
    let old_path = JSC.Value.to_string ctx args.(0) in
    let new_path = JSC.Value.to_string ctx args.(1) in
    let _ = Luv.File.Sync.rename old_path ~to_:new_path in
    JSC.Value.make_undefined ctx

let rename ctx args =
  if Array.length args < 3 then JSC.Value.make_undefined ctx
  else
    let old_path = JSC.Value.to_string ctx args.(0) in
    let new_path = JSC.Value.to_string ctx args.(1) in
    let callback = args.(2) in
    JSC.Value.protect ctx callback;
    Luv.File.rename ~loop old_path ~to_:new_path (fun result ->
        (match result with
        | Error err ->
            call_callback ctx callback
              [| make_error ctx "ENOENT" (Luv.Error.strerror err) |]
        | Ok () -> call_callback ctx callback [| JSC.Value.make_null ctx |]);
        JSC.Value.unprotect ctx callback);
    JSC.Value.make_undefined ctx

let exists_sync ctx args =
  if Array.length args < 1 then JSC.Value.make_bool ctx false
  else
    let path = JSC.Value.to_string ctx args.(0) in
    match Luv.File.Sync.stat path with
    | Error _ -> JSC.Value.make_bool ctx false
    | Ok _ -> JSC.Value.make_bool ctx true

let exists ctx args =
  if Array.length args < 2 then JSC.Value.make_undefined ctx
  else
    let path = JSC.Value.to_string ctx args.(0) in
    let callback = args.(1) in
    JSC.Value.protect ctx callback;
    Luv.File.stat ~loop path (fun result ->
        let exists = match result with Error _ -> false | Ok _ -> true in
        call_callback ctx callback [| JSC.Value.make_bool ctx exists |];
        JSC.Value.unprotect ctx callback);
    JSC.Value.make_undefined ctx

let chmod_sync ctx args =
  if Array.length args < 2 then JSC.Value.make_undefined ctx
  else
    let path = JSC.Value.to_string ctx args.(0) in
    let mode = Int.of_float (JSC.Value.to_number ctx args.(1)) in
    let _ = Luv.File.Sync.chmod path [ `NUMERIC mode ] in
    JSC.Value.make_undefined ctx

let chmod ctx args =
  if Array.length args < 3 then JSC.Value.make_undefined ctx
  else
    let path = JSC.Value.to_string ctx args.(0) in
    let mode = Int.of_float (JSC.Value.to_number ctx args.(1)) in
    let callback = args.(2) in
    JSC.Value.protect ctx callback;
    Luv.File.chmod ~loop path
      [ `NUMERIC mode ]
      (fun result ->
        (match result with
        | Error err ->
            call_callback ctx callback
              [| make_error ctx "ENOENT" (Luv.Error.strerror err) |]
        | Ok () -> call_callback ctx callback [| JSC.Value.make_null ctx |]);
        JSC.Value.unprotect ctx callback);
    JSC.Value.make_undefined ctx

let copy_file_sync ctx args =
  if Array.length args < 2 then JSC.Value.make_undefined ctx
  else
    let src = JSC.Value.to_string ctx args.(0) in
    let dest = JSC.Value.to_string ctx args.(1) in
    let _ = Luv.File.Sync.copyfile src ~to_:dest in
    JSC.Value.make_undefined ctx

let copy_file ctx args =
  if Array.length args < 3 then JSC.Value.make_undefined ctx
  else
    let src = JSC.Value.to_string ctx args.(0) in
    let dest = JSC.Value.to_string ctx args.(1) in
    let callback = args.(Array.length args - 1) in
    JSC.Value.protect ctx callback;
    Luv.File.copyfile ~loop src ~to_:dest (fun result ->
        (match result with
        | Error err ->
            call_callback ctx callback
              [| make_error ctx "ENOENT" (Luv.Error.strerror err) |]
        | Ok () -> call_callback ctx callback [| JSC.Value.make_null ctx |]);
        JSC.Value.unprotect ctx callback);
    JSC.Value.make_undefined ctx

let append_file_sync ctx args =
  if Array.length args < 2 then JSC.Value.make_undefined ctx
  else
    let path = JSC.Value.to_string ctx args.(0) in
    let data = JSC.Value.to_string ctx args.(1) in
    match
      Luv.File.Sync.open_
        ~mode:[ `IRUSR; `IWUSR; `IRGRP; `IROTH ]
        path
        [ `WRONLY; `CREAT; `APPEND ]
    with
    | Error _ -> JSC.Value.make_undefined ctx
    | Ok file ->
        let buffer = Luv.Buffer.from_string data in
        let _ = Luv.File.Sync.write file [ buffer ] in
        let _ = Luv.File.Sync.close file in
        JSC.Value.make_undefined ctx

let realpath_sync ctx args =
  if Array.length args < 1 then JSC.Value.make_undefined ctx
  else
    let path = JSC.Value.to_string ctx args.(0) in
    match Luv.File.Sync.realpath path with
    | Error _ -> JSC.Value.make_undefined ctx
    | Ok resolved -> JSC.Value.make_string ctx resolved

module Promises = struct
  let read_file ctx args =
    if Array.length args < 1 then
      Promise.rejected ctx
        (Promise.make_error ctx "ERR_INVALID_ARG" "path is required")
    else
      let path = JSC.Value.to_string ctx args.(0) in
      Promise.make_safe ctx (fun resolve reject ->
          Luv.File.open_ ~loop path [ `RDONLY ] (fun result ->
              match result with
              | Error err ->
                  let err_obj =
                    make_error ctx "ENOENT" (Luv.Error.strerror err)
                  in
                  reject err_obj
              | Ok file ->
                  let buffer = Luv.Buffer.create 65536 in
                  Luv.File.read ~loop file [ buffer ] (fun read_result ->
                      Luv.File.close ~loop file (fun _ -> ());
                      match read_result with
                      | Error err ->
                          let err_obj =
                            make_error ctx "EIO" (Luv.Error.strerror err)
                          in
                          reject err_obj
                      | Ok n ->
                          let content =
                            Luv.Buffer.to_string
                              (Luv.Buffer.sub buffer ~offset:0
                                 ~length:(Unsigned.Size_t.to_int n))
                          in
                          resolve (JSC.Value.make_string ctx content))))

  let write_file ctx args =
    if Array.length args < 2 then
      Promise.rejected ctx
        (Promise.make_error ctx "ERR_INVALID_ARG" "path and data are required")
    else
      let path = JSC.Value.to_string ctx args.(0) in
      let data = JSC.Value.to_string ctx args.(1) in
      Promise.make_safe ctx (fun resolve reject ->
          Luv.File.open_ ~loop ~mode:[ `IRUSR; `IWUSR; `IRGRP; `IROTH ] path
            [ `WRONLY; `CREAT; `TRUNC ] (fun result ->
              match result with
              | Error err ->
                  let err_obj =
                    make_error ctx "ENOENT" (Luv.Error.strerror err)
                  in
                  reject err_obj
              | Ok file ->
                  let buffer = Luv.Buffer.from_string data in
                  Luv.File.write ~loop file [ buffer ] (fun write_result ->
                      Luv.File.close ~loop file (fun _ -> ());
                      match write_result with
                      | Error err ->
                          let err_obj =
                            make_error ctx "EIO" (Luv.Error.strerror err)
                          in
                          reject err_obj
                      | Ok _ -> resolve (JSC.Value.make_undefined ctx))))

  let stat ctx args =
    if Array.length args < 1 then
      Promise.rejected ctx
        (Promise.make_error ctx "ERR_INVALID_ARG" "path is required")
    else
      let path = JSC.Value.to_string ctx args.(0) in
      Promise.make_safe ctx (fun resolve reject ->
          Luv.File.stat ~loop path (fun result ->
              match result with
              | Error err ->
                  let err_obj =
                    make_error ctx "ENOENT" (Luv.Error.strerror err)
                  in
                  reject err_obj
              | Ok stat_result -> resolve (make_stats ctx stat_result)))

  let mkdir ctx args =
    if Array.length args < 1 then
      Promise.rejected ctx
        (Promise.make_error ctx "ERR_INVALID_ARG" "path is required")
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
      Promise.make_safe ctx (fun resolve reject ->
          Luv.File.mkdir ~loop
            ~mode:[ `NUMERIC mode ]
            path
            (fun result ->
              match result with
              | Error err ->
                  let err_obj =
                    make_error ctx "EEXIST" (Luv.Error.strerror err)
                  in
                  reject err_obj
              | Ok () -> resolve (JSC.Value.make_undefined ctx)))

  let readdir ctx args =
    if Array.length args < 1 then
      Promise.rejected ctx
        (Promise.make_error ctx "ERR_INVALID_ARG" "path is required")
    else
      let path = JSC.Value.to_string ctx args.(0) in
      Promise.make_safe ctx (fun resolve reject ->
          Luv.File.opendir ~loop path (fun result ->
              match result with
              | Error err ->
                  let err_obj =
                    make_error ctx "ENOENT" (Luv.Error.strerror err)
                  in
                  reject err_obj
              | Ok dir ->
                  Luv.File.readdir ~loop dir (fun read_result ->
                      let entries =
                        match read_result with
                        | Error _ -> [||]
                        | Ok arr ->
                            Array.map arr ~f:(fun entry ->
                                JSC.Value.make_string ctx entry.name)
                      in
                      Luv.File.closedir ~loop dir (fun _ -> ());
                      resolve (JSC.Object.make_array ctx entries))))

  let unlink ctx args =
    if Array.length args < 1 then
      Promise.rejected ctx
        (Promise.make_error ctx "ERR_INVALID_ARG" "path is required")
    else
      let path = JSC.Value.to_string ctx args.(0) in
      Promise.make_safe ctx (fun resolve reject ->
          Luv.File.unlink ~loop path (fun result ->
              match result with
              | Error err ->
                  let err_obj =
                    make_error ctx "ENOENT" (Luv.Error.strerror err)
                  in
                  reject err_obj
              | Ok () -> resolve (JSC.Value.make_undefined ctx)))

  let rmdir ctx args =
    if Array.length args < 1 then
      Promise.rejected ctx
        (Promise.make_error ctx "ERR_INVALID_ARG" "path is required")
    else
      let path = JSC.Value.to_string ctx args.(0) in
      Promise.make_safe ctx (fun resolve reject ->
          Luv.File.rmdir ~loop path (fun result ->
              match result with
              | Error err ->
                  let err_obj =
                    make_error ctx "ENOTEMPTY" (Luv.Error.strerror err)
                  in
                  reject err_obj
              | Ok () -> resolve (JSC.Value.make_undefined ctx)))

  let rename ctx args =
    if Array.length args < 2 then
      Promise.rejected ctx
        (Promise.make_error ctx "ERR_INVALID_ARG"
           "old path and new path are required")
    else
      let old_path = JSC.Value.to_string ctx args.(0) in
      let new_path = JSC.Value.to_string ctx args.(1) in
      Promise.make_safe ctx (fun resolve reject ->
          Luv.File.rename ~loop old_path ~to_:new_path (fun result ->
              match result with
              | Error err ->
                  let err_obj =
                    make_error ctx "ENOENT" (Luv.Error.strerror err)
                  in
                  reject err_obj
              | Ok () -> resolve (JSC.Value.make_undefined ctx)))

  let copy_file ctx args =
    if Array.length args < 2 then
      Promise.rejected ctx
        (Promise.make_error ctx "ERR_INVALID_ARG" "src and dest are required")
    else
      let src = JSC.Value.to_string ctx args.(0) in
      let dest = JSC.Value.to_string ctx args.(1) in
      Promise.make_safe ctx (fun resolve reject ->
          Luv.File.copyfile ~loop src ~to_:dest (fun result ->
              match result with
              | Error err ->
                  let err_obj =
                    make_error ctx "ENOENT" (Luv.Error.strerror err)
                  in
                  reject err_obj
              | Ok () -> resolve (JSC.Value.make_undefined ctx)))

  let chmod ctx args =
    if Array.length args < 2 then
      Promise.rejected ctx
        (Promise.make_error ctx "ERR_INVALID_ARG" "path and mode are required")
    else
      let path = JSC.Value.to_string ctx args.(0) in
      let mode = Int.of_float (JSC.Value.to_number ctx args.(1)) in
      Promise.make_safe ctx (fun resolve reject ->
          Luv.File.chmod ~loop path
            [ `NUMERIC mode ]
            (fun result ->
              match result with
              | Error err ->
                  let err_obj =
                    make_error ctx "ENOENT" (Luv.Error.strerror err)
                  in
                  reject err_obj
              | Ok () -> resolve (JSC.Value.make_undefined ctx)))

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
  JSC.Object.set_property ctx global "fs" fs;
  JSC.Object.set_property ctx global "readFile" (make_fn "readFile" read_file);
  JSC.Object.set_property ctx global "writeFile"
    (make_fn "writeFile" write_file);
  JSC.Object.set_property ctx global "readFileSync"
    (make_fn "readFileSync" read_file_sync);
  JSC.Object.set_property ctx global "writeFileSync"
    (make_fn "writeFileSync" write_file_sync);
  Promises.register ctx fs
