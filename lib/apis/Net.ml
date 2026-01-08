(** Net API - TCP/UDP socket support using native event loop

    Provides non-blocking socket operations integrated with the I/O backend.
*)

(* Helper to convert between fd int and Unix.file_descr *)
let fd_of_int (fd : int) : Unix.file_descr = Stdlib.Obj.magic fd
let int_of_fd (fd : Unix.file_descr) : int = Stdlib.Obj.magic fd

(* Socket registry - maps fd to callbacks *)
module Socket_registry = struct
  type socket_state =
    | Connecting
    | Connected
    | Listening
    | Closed

  type socket_info = {
    mutable state : socket_state;
    mutable on_connect : (JSC.Context.t * JSC.Object.t) option;
    mutable on_data : (JSC.Context.t * JSC.Object.t) option;
    mutable on_close : (JSC.Context.t * JSC.Object.t) option;
    mutable on_error : (JSC.Context.t * JSC.Object.t) option;
    mutable on_connection : (JSC.Context.t * JSC.Object.t) option; (* for servers *)
    read_buffer : bytes;
    mutable write_queue : string list;
    mutable write_offset : int;
  }

  let sockets : (int, socket_info) Hashtbl.t = Hashtbl.create (module Int)

  let create fd =
    let info = {
      state = Connecting;
      on_connect = None;
      on_data = None;
      on_close = None;
      on_error = None;
      on_connection = None;
      read_buffer = Bytes.create 65536; (* 64KB read buffer *)
      write_queue = [];
      write_offset = 0;
    } in
    Hashtbl.set sockets ~key:fd ~data:info;
    info

  let find fd = Hashtbl.find sockets fd

  let remove fd =
    match Hashtbl.find sockets fd with
    | Some info ->
        (* Unprotect all callbacks *)
        (match info.on_connect with
         | Some (ctx, cb) -> JSC.Value.unprotect ctx cb
         | None -> ());
        (match info.on_data with
         | Some (ctx, cb) -> JSC.Value.unprotect ctx cb
         | None -> ());
        (match info.on_close with
         | Some (ctx, cb) -> JSC.Value.unprotect ctx cb
         | None -> ());
        (match info.on_error with
         | Some (ctx, cb) -> JSC.Value.unprotect ctx cb
         | None -> ());
        (match info.on_connection with
         | Some (ctx, cb) -> JSC.Value.unprotect ctx cb
         | None -> ());
        Hashtbl.remove sockets fd
    | None -> ()

  let _count () = Hashtbl.length sockets
end

(* Helper to set socket non-blocking *)
let set_nonblocking fd =
  Unix.set_nonblock fd

(* Helper to call JS callback safely *)
let call_callback ctx callback args =
  match JSC.Object.call_as_function ctx callback args with
  | Ok _ -> ()
  | Error exn_value ->
      let exn = JSC.Exception.of_js_value ctx exn_value in
      Stdio.eprintf "Uncaught exception in socket callback: %s\n%!"
        (JSC.Exception.to_string exn)

(* Create error object *)
let make_error ctx code msg =
  let err_obj = JSC.Object.make ctx in
  JSC.Object.set_property ctx err_obj "code" (JSC.Value.make_string ctx code);
  JSC.Object.set_property ctx err_obj "message" (JSC.Value.make_string ctx msg);
  err_obj

(* Forward declarations for mutually recursive functions *)
let make_socket_object_ref : (JSC.Context.t -> int -> JSC.Object.t) ref =
  ref (fun _ _ -> failwith "not initialized")

(* Handle readable event on a socket *)
let handle_readable fd info =
  match info.Socket_registry.state with
  | Socket_registry.Listening ->
      (* Accept new connection *)
      (match info.on_connection with
       | Some (ctx, callback) ->
           (try
             let client_fd, _addr = Unix.accept (fd_of_int fd) in
             let client_fd_int = int_of_fd client_fd in
             set_nonblocking client_fd;

             (* Create socket info for client *)
             let client_info = Socket_registry.create client_fd_int in
             client_info.state <- Socket_registry.Connected;
             Event_loop.incr_pending_io ();

             (* Register with I/O backend *)
             let backend = Lazy.force Event_loop.io_backend in
             Io_backend.add backend ~fd:client_fd_int Io_backend.Read;

             (* Create JS socket object for the client *)
             let client_socket = !make_socket_object_ref ctx client_fd_int in
             call_callback ctx callback [| client_socket |]
           with Unix.Unix_error (err, _, _) ->
             match info.on_error with
             | Some (ctx, cb) ->
                 let err_obj = make_error ctx "ECONNABORTED" (Unix.error_message err) in
                 call_callback ctx cb [| err_obj |]
             | None -> ())
       | None -> ())
  | Socket_registry.Connected ->
      (* Read data *)
      (match info.on_data with
       | Some (ctx, callback) ->
           (try
             let n = Unix.read (fd_of_int fd)
                       info.read_buffer 0 (Bytes.length info.read_buffer) in
             if n = 0 then begin
               (* Connection closed *)
               info.state <- Socket_registry.Closed;
               let backend = Lazy.force Event_loop.io_backend in
               Io_backend.remove backend ~fd;
               Event_loop.decr_pending_io ();
               (match info.on_close with
                | Some (ctx, cb) -> call_callback ctx cb [||]
                | None -> ());
               Socket_registry.remove fd
             end else begin
               let data = Bytes.To_string.sub info.read_buffer ~pos:0 ~len:n in
               let js_data = JSC.Value.make_string ctx data in
               call_callback ctx callback [| js_data |]
             end
           with
           | Unix.Unix_error (Unix.EAGAIN, _, _)
           | Unix.Unix_error (Unix.EWOULDBLOCK, _, _) -> ()
           | Unix.Unix_error (err, _, _) ->
               match info.on_error with
               | Some (ctx, cb) ->
                   let err_obj = make_error ctx "EIO" (Unix.error_message err) in
                   call_callback ctx cb [| err_obj |]
               | None -> ())
       | None -> ())
  | Socket_registry.Connecting ->
      (* Shouldn't happen, but handle gracefully *)
      ()
  | Socket_registry.Closed -> ()

(* Handle writable event on a socket *)
let handle_writable fd info =
  match info.Socket_registry.state with
  | Socket_registry.Connecting ->
      (* Connection completed - check for errors first *)
      let sock = fd_of_int fd in
      let err = Unix.getsockopt_error sock in
      (match err with
       | Some _ ->
           (* Connection failed *)
           info.state <- Socket_registry.Closed;
           let backend = Lazy.force Event_loop.io_backend in
           Io_backend.remove backend ~fd;
           Event_loop.decr_pending_io ();
           (match info.on_error with
            | Some (ctx, cb) ->
                let err_obj = make_error ctx "ECONNREFUSED" "Connection refused" in
                call_callback ctx cb [| err_obj |]
            | None -> ());
           Socket_registry.remove fd
       | None ->
           info.state <- Socket_registry.Connected;
           let backend = Lazy.force Event_loop.io_backend in
           (* Switch to read-only monitoring *)
           Io_backend.modify backend ~fd Io_backend.Read;
           (match info.on_connect with
            | Some (ctx, callback) -> call_callback ctx callback [||]
            | None -> ()))
  | Socket_registry.Connected ->
      (* Can write more data *)
      (match info.write_queue with
       | [] ->
           (* Nothing to write, switch to read-only *)
           let backend = Lazy.force Event_loop.io_backend in
           Io_backend.modify backend ~fd Io_backend.Read
       | data :: rest ->
           (try
             let to_write = String.length data - info.write_offset in
             let n = Unix.write_substring (fd_of_int fd)
                       data info.write_offset to_write in
             if n = to_write then begin
               info.write_queue <- rest;
               info.write_offset <- 0;
               if List.is_empty rest then begin
                 let backend = Lazy.force Event_loop.io_backend in
                 Io_backend.modify backend ~fd Io_backend.Read
               end
             end else begin
               info.write_offset <- info.write_offset + n
             end
           with
           | Unix.Unix_error (Unix.EAGAIN, _, _)
           | Unix.Unix_error (Unix.EWOULDBLOCK, _, _) -> ()
           | Unix.Unix_error (err, _, _) ->
               match info.on_error with
               | Some (ctx, cb) ->
                   let err_obj = make_error ctx "EIO" (Unix.error_message err) in
                   call_callback ctx cb [| err_obj |]
               | None -> ()))
  | Socket_registry.Listening -> ()
  | Socket_registry.Closed -> ()

(* Handle error event on a socket *)
let handle_error fd info =
  info.Socket_registry.state <- Socket_registry.Closed;
  let backend = Lazy.force Event_loop.io_backend in
  Io_backend.remove backend ~fd;
  Event_loop.decr_pending_io ();
  (try Unix.close (fd_of_int fd) with _ -> ());
  (match info.on_error with
   | Some (ctx, cb) ->
       let err_obj = make_error ctx "ECONNRESET" "Connection reset" in
       call_callback ctx cb [| err_obj |]
   | None -> ());
  Socket_registry.remove fd

(* Create a JS socket object *)
let make_socket_object ctx fd =
  let obj = JSC.Object.make ctx in

  (* Store fd on the object *)
  JSC.Object.set_property ctx obj "_fd" (JSC.Value.make_number ctx (Float.of_int fd));

  (* on(event, callback) *)
  let on_fn = JSC.Object.make_function_with_callback ctx (Some "on")
    (fun ctx args ->
      if Array.length args >= 2 then begin
        let event = JSC.Value.to_string ctx args.(0) in
        let callback = args.(1) in
        match Socket_registry.find fd with
        | Some info ->
            JSC.Value.protect ctx callback;
            (match event with
             | "connect" -> info.on_connect <- Some (ctx, callback)
             | "data" -> info.on_data <- Some (ctx, callback)
             | "close" -> info.on_close <- Some (ctx, callback)
             | "error" -> info.on_error <- Some (ctx, callback)
             | "connection" -> info.on_connection <- Some (ctx, callback)
             | _ -> JSC.Value.unprotect ctx callback)
        | None -> ()
      end;
      obj)
  in

  (* write(data) *)
  let write_fn = JSC.Object.make_function_with_callback ctx (Some "write")
    (fun ctx args ->
      if Array.length args >= 1 then begin
        let data = JSC.Value.to_string ctx args.(0) in
        match Socket_registry.find fd with
        | Some info when Poly.(info.state = Socket_registry.Connected) ->
            info.write_queue <- info.write_queue @ [data];
            (* Enable write monitoring *)
            let backend = Lazy.force Event_loop.io_backend in
            Io_backend.modify backend ~fd Io_backend.ReadWrite
        | _ -> ()
      end;
      JSC.Value.make_bool ctx true)
  in

  (* end([data]) - write data and close *)
  let end_fn = JSC.Object.make_function_with_callback ctx (Some "end")
    (fun ctx args ->
      (if Array.length args >= 1 && not (JSC.Value.is_undefined ctx args.(0)) then
        let data = JSC.Value.to_string ctx args.(0) in
        match Socket_registry.find fd with
        | Some info when Poly.(info.state = Socket_registry.Connected) ->
            info.write_queue <- info.write_queue @ [data]
        | _ -> ());
      (* Close the socket *)
      (match Socket_registry.find fd with
       | Some info ->
           info.state <- Socket_registry.Closed;
           let backend = Lazy.force Event_loop.io_backend in
           Io_backend.remove backend ~fd;
           Event_loop.decr_pending_io ();
           (try Unix.close (fd_of_int fd) with _ -> ());
           (match info.on_close with
            | Some (ctx, cb) -> call_callback ctx cb [||]
            | None -> ());
           Socket_registry.remove fd
       | None -> ());
      JSC.Value.make_undefined ctx)
  in

  (* destroy() - forcefully close *)
  let destroy_fn = JSC.Object.make_function_with_callback ctx (Some "destroy")
    (fun _ctx _args ->
      (match Socket_registry.find fd with
       | Some info ->
           info.state <- Socket_registry.Closed;
           let backend = Lazy.force Event_loop.io_backend in
           Io_backend.remove backend ~fd;
           Event_loop.decr_pending_io ();
           (try Unix.close (fd_of_int fd) with _ -> ());
           Socket_registry.remove fd
       | None -> ());
      JSC.Value.make_undefined ctx)
  in

  (* setEncoding(encoding) - we only support utf8 for now *)
  let set_encoding_fn = JSC.Object.make_function_with_callback ctx (Some "setEncoding")
    (fun _ctx _args -> obj)
  in

  (* remoteAddress *)
  let remote_address =
    try
      let addr = Unix.getpeername (fd_of_int fd) in
      match addr with
      | Unix.ADDR_INET (ip, _) -> JSC.Value.make_string ctx (Unix.string_of_inet_addr ip)
      | _ -> JSC.Value.make_undefined ctx
    with _ -> JSC.Value.make_undefined ctx
  in

  (* remotePort *)
  let remote_port =
    try
      let addr = Unix.getpeername (fd_of_int fd) in
      match addr with
      | Unix.ADDR_INET (_, port) -> JSC.Value.make_number ctx (Float.of_int port)
      | _ -> JSC.Value.make_undefined ctx
    with _ -> JSC.Value.make_undefined ctx
  in

  JSC.Object.set_property ctx obj "on" on_fn;
  JSC.Object.set_property ctx obj "write" write_fn;
  JSC.Object.set_property ctx obj "end" end_fn;
  JSC.Object.set_property ctx obj "destroy" destroy_fn;
  JSC.Object.set_property ctx obj "setEncoding" set_encoding_fn;
  JSC.Object.set_property ctx obj "remoteAddress" remote_address;
  JSC.Object.set_property ctx obj "remotePort" remote_port;

  obj

(* Initialize the forward reference *)
let () = make_socket_object_ref := make_socket_object

(* Process I/O events - called from event loop *)
let process_io_events events =
  Array.iter events ~f:(fun event ->
    let fd = event.Io_backend.fd in
    match Socket_registry.find fd with
    | Some info ->
        if event.error then handle_error fd info
        else begin
          if event.readable then handle_readable fd info;
          if event.writable then handle_writable fd info
        end
    | None -> ()
  )

(* net.connect(port, [host], [callback]) *)
let connect ctx args =
  Event_loop.init ();

  if Array.length args < 1 then
    JSC.Value.make_undefined ctx
  else begin
    let port = Int.of_float (JSC.Value.to_number ctx args.(0)) in
    let host =
      if Array.length args >= 2 && JSC.Value.is_string ctx args.(1) then
        JSC.Value.to_string ctx args.(1)
      else "127.0.0.1"
    in
    let callback =
      if Array.length args >= 3 && JSC.Object.is_function ctx args.(2) then
        Some args.(2)
      else if Array.length args >= 2 && JSC.Object.is_function ctx args.(1) then
        Some args.(1)
      else None
    in

    try
      (* Create socket *)
      let sock = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
      let fd = (int_of_fd sock) in
      set_nonblocking sock;

      (* Create socket info *)
      let info = Socket_registry.create fd in
      info.state <- Socket_registry.Connecting;
      Event_loop.incr_pending_io ();

      (* Create JS socket object *)
      let socket_obj = make_socket_object ctx fd in

      (* Set up connect callback if provided *)
      (match callback with
       | Some cb ->
           JSC.Value.protect ctx cb;
           info.on_connect <- Some (ctx, cb)
       | None -> ());

      (* Register with I/O backend for write (to detect connection completion) *)
      let backend = Lazy.force Event_loop.io_backend in
      Io_backend.add backend ~fd Io_backend.ReadWrite;

      (* Start async connect *)
      let addr = Unix.ADDR_INET (Unix.inet_addr_of_string host, port) in
      (try
        Unix.connect sock addr;
        (* Immediate connection (unlikely for TCP) *)
        info.state <- Socket_registry.Connected;
        Io_backend.modify backend ~fd Io_backend.Read;
        (match info.on_connect with
         | Some (ctx, cb) -> call_callback ctx cb [||]
         | None -> ())
      with
      | Unix.Unix_error (Unix.EINPROGRESS, _, _) ->
          (* Connection in progress - normal for non-blocking *)
          ()
      | Unix.Unix_error (err, _, _) ->
          info.state <- Socket_registry.Closed;
          Io_backend.remove backend ~fd;
          Event_loop.decr_pending_io ();
          (try Unix.close sock with _ -> ());
          (match info.on_error with
           | Some (ctx, cb) ->
               let err_obj = make_error ctx "ECONNREFUSED" (Unix.error_message err) in
               call_callback ctx cb [| err_obj |]
           | None -> ());
          Socket_registry.remove fd);

      socket_obj
    with Unix.Unix_error (err, _, _) ->
      let err_obj = make_error ctx "ESOCKET" (Unix.error_message err) in
      (* Return a dummy socket that will emit error *)
      let socket_obj = JSC.Object.make ctx in
      let on_fn = JSC.Object.make_function_with_callback ctx (Some "on")
        (fun ctx args ->
          if Array.length args >= 2 then begin
            let event = JSC.Value.to_string ctx args.(0) in
            let cb = args.(1) in
            if String.equal event "error" then
              call_callback ctx cb [| err_obj |]
          end;
          socket_obj)
      in
      JSC.Object.set_property ctx socket_obj "on" on_fn;
      socket_obj
  end

(* net.createServer([options], [connectionListener]) *)
let create_server ctx args =
  Event_loop.init ();

  let connection_listener =
    if Array.length args >= 1 && JSC.Object.is_function ctx args.(0) then
      Some args.(0)
    else if Array.length args >= 2 && JSC.Object.is_function ctx args.(1) then
      Some args.(1)
    else None
  in

  let server = JSC.Object.make ctx in
  let server_fd = ref (-1) in

  (* listen(port, [host], [callback]) *)
  let listen_fn = JSC.Object.make_function_with_callback ctx (Some "listen")
    (fun ctx args ->
      (if Array.length args >= 1 then begin
        let port = Int.of_float (JSC.Value.to_number ctx args.(0)) in
        let host =
          if Array.length args >= 2 && JSC.Value.is_string ctx args.(1) then
            JSC.Value.to_string ctx args.(1)
          else "0.0.0.0"
        in
        let callback =
          if Array.length args >= 3 && JSC.Object.is_function ctx args.(2) then
            Some args.(2)
          else if Array.length args >= 2 && JSC.Object.is_function ctx args.(1) then
            Some args.(1)
          else None
        in

        try
          let sock = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
          let fd = (int_of_fd sock) in
          server_fd := fd;
          set_nonblocking sock;

          (* Allow address reuse *)
          Unix.setsockopt sock Unix.SO_REUSEADDR true;

          (* Bind and listen *)
          let addr = Unix.ADDR_INET (Unix.inet_addr_of_string host, port) in
          Unix.bind sock addr;
          Unix.listen sock 128;

          (* Create socket info *)
          let info = Socket_registry.create fd in
          info.state <- Socket_registry.Listening;
          Event_loop.incr_pending_io ();

          (* Set up connection listener *)
          (match connection_listener with
           | Some cb ->
               JSC.Value.protect ctx cb;
               info.on_connection <- Some (ctx, cb)
           | None -> ());

          (* Register with I/O backend for read (to accept connections) *)
          let backend = Lazy.force Event_loop.io_backend in
          Io_backend.add backend ~fd Io_backend.Read;

          (* Call listening callback *)
          (match callback with
           | Some cb -> call_callback ctx cb [||]
           | None -> ())
        with Unix.Unix_error (err, _, _) ->
          Stdio.eprintf "Server listen error: %s\n%!" (Unix.error_message err)
      end);
      server)
  in

  (* close([callback]) *)
  let close_fn = JSC.Object.make_function_with_callback ctx (Some "close")
    (fun ctx args ->
      if !server_fd >= 0 then begin
        let fd = !server_fd in
        (match Socket_registry.find fd with
         | Some _ ->
             let backend = Lazy.force Event_loop.io_backend in
             Io_backend.remove backend ~fd;
             Event_loop.decr_pending_io ();
             (try Unix.close (fd_of_int fd) with _ -> ());
             Socket_registry.remove fd
         | None -> ());
        server_fd := -1;

        (* Call close callback *)
        if Array.length args >= 1 && JSC.Object.is_function ctx args.(0) then
          call_callback ctx args.(0) [||]
      end;
      server)
  in

  (* on(event, callback) for server events *)
  let on_fn = JSC.Object.make_function_with_callback ctx (Some "on")
    (fun ctx args ->
      if Array.length args >= 2 && !server_fd >= 0 then begin
        let event = JSC.Value.to_string ctx args.(0) in
        let callback = args.(1) in
        match Socket_registry.find !server_fd with
        | Some info ->
            JSC.Value.protect ctx callback;
            (match event with
             | "connection" -> info.on_connection <- Some (ctx, callback)
             | "error" -> info.on_error <- Some (ctx, callback)
             | "close" -> info.on_close <- Some (ctx, callback)
             | _ -> JSC.Value.unprotect ctx callback)
        | None -> ()
      end;
      server)
  in

  (* address() *)
  let address_fn = JSC.Object.make_function_with_callback ctx (Some "address")
    (fun ctx _args ->
      if !server_fd >= 0 then begin
        try
          let addr = Unix.getsockname (fd_of_int !server_fd) in
          match addr with
          | Unix.ADDR_INET (ip, port) ->
              let obj = JSC.Object.make ctx in
              JSC.Object.set_property ctx obj "address"
                (JSC.Value.make_string ctx (Unix.string_of_inet_addr ip));
              JSC.Object.set_property ctx obj "port"
                (JSC.Value.make_number ctx (Float.of_int port));
              JSC.Object.set_property ctx obj "family"
                (JSC.Value.make_string ctx "IPv4");
              obj
          | _ -> JSC.Value.make_null ctx
        with _ -> JSC.Value.make_null ctx
      end else
        JSC.Value.make_null ctx)
  in

  JSC.Object.set_property ctx server "listen" listen_fn;
  JSC.Object.set_property ctx server "close" close_fn;
  JSC.Object.set_property ctx server "on" on_fn;
  JSC.Object.set_property ctx server "address" address_fn;

  server

(* Register the net module *)
let register ctx =
  let global = JSC.Context.global_object ctx in
  let net = JSC.Object.make ctx in

  let make_fn name callback =
    JSC.Object.make_function_with_callback ctx (Some name) callback
  in

  JSC.Object.set_property ctx net "connect" (make_fn "connect" connect);
  JSC.Object.set_property ctx net "createConnection" (make_fn "createConnection" connect);
  JSC.Object.set_property ctx net "createServer" (make_fn "createServer" create_server);

  JSC.Object.set_property ctx global "net" net
