(* Helper to convert between fd int and Unix.file_descr
   OxCaml: would be [@zero_alloc] *)
let fd_of_int (fd : int) : Unix.file_descr = Stdlib.Obj.magic fd
let int_of_fd (fd : Unix.file_descr) : int = Stdlib.Obj.magic fd

(* HTTP connection state *)
module Connection_state = struct
  type t = {
    fd : int;
    conn : Httpun.Server_connection.t;
    read_buffer : Bigstringaf.t;
    mutable closed : bool;
    mutable write_yielded : bool;  (* Track if we're waiting for yield callback *)
    (* JS callbacks - for future use *)
    on_close : (JSC.Context.t * JSC.Object.t) option;
  }

  let connections : (int, t) Hashtbl.t = Hashtbl.create (module Int)

  let create fd conn =
    let state = {
      fd;
      conn;
      read_buffer = Bigstringaf.create 16384; (* 16KB read buffer *)
      closed = false;
      write_yielded = false;
      on_close = None;
    } in
    Hashtbl.set connections ~key:fd ~data:state;
    state

  let find fd = Hashtbl.find connections fd

  let remove fd =
    match Hashtbl.find connections fd with
    | Some state ->
        (* Unprotect callbacks *)
        (match state.on_close with
         | Some (ctx, cb) -> JSC.Value.unprotect ctx cb
         | None -> ());
        Hashtbl.remove connections fd
    | None -> ()
end

(* Helper to call JS callback safely *)
let call_callback ctx callback args =
  match JSC.Object.call_as_function ctx callback args with
  | Ok _ -> ()
  | Error exn_value ->
      let exn = JSC.Exception.of_js_value ctx exn_value in
      Stdio.eprintf "Uncaught exception in HTTP callback: %s\n%!"
        (JSC.Exception.to_string exn)

(* Convert httpun Request to JS object *)
let request_to_js ctx (req : Httpun.Request.t) =
  let obj = JSC.Object.make ctx in

  (* Method - use httpun's to_string *)
  let method_str = Httpun.Method.to_string req.meth in
  JSC.Object.set_property ctx obj "method" (JSC.Value.make_string ctx method_str);

  (* URL/target *)
  JSC.Object.set_property ctx obj "url" (JSC.Value.make_string ctx req.target);

  (* HTTP version *)
  let version_str = Printf.sprintf "%d.%d" req.version.major req.version.minor in
  JSC.Object.set_property ctx obj "httpVersion" (JSC.Value.make_string ctx version_str);

  (* Headers as object *)
  let headers_obj = JSC.Object.make ctx in
  Httpun.Headers.iter ~f:(fun name value ->
    (* Convert header name to lowercase for Node.js compatibility *)
    let name_lower = String.lowercase name in
    JSC.Object.set_property ctx headers_obj name_lower (JSC.Value.make_string ctx value)
  ) req.headers;
  JSC.Object.set_property ctx obj "headers" headers_obj;

  obj

(* Create a JS response object that wraps httpun's response writer *)
let make_response_object ctx (reqd : Httpun.Reqd.t) =
  let obj = JSC.Object.make ctx in
  let headers_sent = ref false in
  let status_code = ref 200 in
  let response_headers = ref [] in
  let body_writer = ref None in

  (* res.statusCode = number *)
  let set_status_code = JSC.Object.make_function_with_callback ctx (Some "setStatusCode")
    (fun ctx args ->
      if Array.length args >= 1 then
        status_code := Int.of_float (JSC.Value.to_number ctx args.(0));
      JSC.Value.make_undefined ctx)
  in

  (* res.setHeader(name, value) *)
  let set_header = JSC.Object.make_function_with_callback ctx (Some "setHeader")
    (fun ctx args ->
      if Array.length args >= 2 then begin
        let name = JSC.Value.to_string ctx args.(0) in
        let value = JSC.Value.to_string ctx args.(1) in
        response_headers := (name, value) :: !response_headers
      end;
      obj)
  in

  (* res.writeHead(statusCode, [statusMessage], [headers])
     Note: We support common header names but not arbitrary objects.
     Use setHeader() for full control. *)
  let write_head = JSC.Object.make_function_with_callback ctx (Some "writeHead")
    (fun ctx args ->
      if not !headers_sent && Array.length args >= 1 then begin
        status_code := Int.of_float (JSC.Value.to_number ctx args.(0));
        (* Check for headers object - we support common headers *)
        let headers_arg =
          if Array.length args >= 3 && JSC.Value.is_object ctx args.(2) then
            Some args.(2)
          else if Array.length args >= 2 && JSC.Value.is_object ctx args.(1) then
            Some args.(1)
          else None
        in
        match headers_arg with
        | Some headers_obj ->
            (* Check common header names *)
            let common_headers = [
              "content-type"; "Content-Type";
              "content-length"; "Content-Length";
              "cache-control"; "Cache-Control";
              "connection"; "Connection";
              "transfer-encoding"; "Transfer-Encoding";
              "location"; "Location";
              "set-cookie"; "Set-Cookie";
              "access-control-allow-origin"; "Access-Control-Allow-Origin";
              "access-control-allow-methods"; "Access-Control-Allow-Methods";
              "access-control-allow-headers"; "Access-Control-Allow-Headers";
            ] in
            List.iter common_headers ~f:(fun name ->
              let value = JSC.Object.get_property ctx headers_obj name in
              if not (JSC.Value.is_undefined ctx value) then
                response_headers := (name, JSC.Value.to_string ctx value) :: !response_headers
            )
        | None -> ()
      end;
      obj)
  in

  (* Helper to send headers if not sent yet, returns body writer *)
  let ensure_headers_sent () =
    if not !headers_sent then begin
      headers_sent := true;
      let status = Httpun.Status.of_code !status_code in
      let headers = Httpun.Headers.of_list (List.rev !response_headers) in
      let response = Httpun.Response.create ~headers status in
      let writer = Httpun.Reqd.respond_with_streaming reqd response in
      body_writer := Some writer;
      writer
    end else
      match !body_writer with
      | Some w -> w
      | None -> failwith "Headers sent but no body writer"
  in

  (* res.write(data) *)
  let write = JSC.Object.make_function_with_callback ctx (Some "write")
    (fun ctx args ->
      if Array.length args >= 1 then begin
        let data = JSC.Value.to_string ctx args.(0) in
        let writer = ensure_headers_sent () in
        Httpun.Body.Writer.write_string writer data
      end;
      JSC.Value.make_bool ctx true)
  in

  (* res.end([data]) *)
  let end_response = JSC.Object.make_function_with_callback ctx (Some "end")
    (fun ctx args ->
      let data =
        if Array.length args >= 1 && not (JSC.Value.is_undefined ctx args.(0)) then
          JSC.Value.to_string ctx args.(0)
        else ""
      in
      (* Add Content-Length if not already set *)
      if not (List.exists !response_headers ~f:(fun (k, _) ->
        String.equal (String.lowercase k) "content-length")) then begin
        response_headers := ("content-length", Int.to_string (String.length data)) :: !response_headers
      end;
      (* Add Connection: close to ensure client knows response is complete *)
      if not (List.exists !response_headers ~f:(fun (k, _) ->
        String.equal (String.lowercase k) "connection")) then begin
        response_headers := ("connection", "close") :: !response_headers
      end;
      let writer = ensure_headers_sent () in
      if String.length data > 0 then
        Httpun.Body.Writer.write_string writer data;
      Httpun.Body.Writer.close writer;
      JSC.Value.make_undefined ctx)
  in

  JSC.Object.set_property ctx obj "statusCode" (JSC.Value.make_number ctx 200.0);
  JSC.Object.set_property ctx obj "setStatusCode" set_status_code;
  JSC.Object.set_property ctx obj "setHeader" set_header;
  JSC.Object.set_property ctx obj "writeHead" write_head;
  JSC.Object.set_property ctx obj "write" write;
  JSC.Object.set_property ctx obj "end" end_response;

  obj

(* Process writes for a connection *)
let rec process_writes state =
  (* Don't process if we're already waiting for a yield callback *)
  if state.Connection_state.write_yielded then ()
  else begin
    match Httpun.Server_connection.next_write_operation state.Connection_state.conn with
    | `Write iovecs ->
        (* Write all iovecs to the socket *)
        let total_written = ref 0 in
        let write_failed = ref false in
        List.iter iovecs ~f:(fun iovec ->
          if not !write_failed then begin
            let { Httpun.IOVec.buffer; off; len } = iovec in
            let bytes = Bytes.create len in
            Bigstringaf.blit_to_bytes buffer ~src_off:off bytes ~dst_off:0 ~len;
            try
              let n = Unix.write (fd_of_int state.fd) bytes 0 len in
              total_written := !total_written + n
            with
            | Unix.Unix_error (Unix.EAGAIN, _, _)
            | Unix.Unix_error (Unix.EWOULDBLOCK, _, _) -> ()
            | Unix.Unix_error _ -> write_failed := true
          end
        );
        if !write_failed then
          Httpun.Server_connection.report_write_result state.conn `Closed
        else begin
          Httpun.Server_connection.report_write_result state.conn (`Ok !total_written);
          process_writes state
        end
    | `Yield ->
        (* Register to be called back when there's more to write *)
        state.write_yielded <- true;
        Httpun.Server_connection.yield_writer state.conn (fun () ->
          state.write_yielded <- false;
          process_writes state
        )
    | `Close _ ->
        if not state.closed then begin
          (* Mark connection as closed and clean up *)
          state.closed <- true;
          let backend = Lazy.force Event_loop.io_backend in
          Io_backend.remove backend ~fd:state.fd;
          Event_loop.decr_pending_io ();
          (try Unix.close (fd_of_int state.fd) with _ -> ());
          Connection_state.remove state.fd
        end
  end

(* Handle readable event - feed data to httpun *)
let rec handle_readable state =
  if state.Connection_state.closed then ()
  else begin
    (* Check what httpun wants *)
    match Httpun.Server_connection.next_read_operation state.conn with
    | `Read ->
        (* Read from socket into bigstring buffer *)
        let bytes_buf = Bytes.create (Bigstringaf.length state.read_buffer) in
        (try
          let n = Unix.read (fd_of_int state.fd) bytes_buf 0 (Bytes.length bytes_buf) in
          if n = 0 then begin
            (* EOF *)
            let _ = Httpun.Server_connection.read_eof state.conn
                      state.read_buffer ~off:0 ~len:0 in
            state.closed <- true
          end else begin
            (* Copy to bigstring and feed to httpun *)
            Bigstringaf.blit_from_bytes bytes_buf ~src_off:0
              state.read_buffer ~dst_off:0 ~len:n;
            let consumed = Httpun.Server_connection.read state.conn
                            state.read_buffer ~off:0 ~len:n in
            ignore (consumed : int)
          end
        with
        | Unix.Unix_error (Unix.EAGAIN, _, _)
        | Unix.Unix_error (Unix.EWOULDBLOCK, _, _) -> ()
        | Unix.Unix_error _ ->
            state.closed <- true);

        (* Process any pending writes *)
        process_writes state
    | `Yield ->
        Httpun.Server_connection.yield_reader state.conn (fun () ->
          handle_readable state
        )
    | `Close ->
        state.closed <- true
  end

(* Handle I/O events for HTTP client connections *)
let process_connection_events events =
  Array.iter events ~f:(fun event ->
    let fd = event.Io_backend.fd in
    match Connection_state.find fd with
    | Some state ->
        if event.error || state.closed then begin
          (* Close the connection *)
          state.closed <- true;
          Httpun.Server_connection.shutdown state.conn;
          let backend = Lazy.force Event_loop.io_backend in
          Io_backend.remove backend ~fd;
          Event_loop.decr_pending_io ();
          (try Unix.close (fd_of_int fd) with _ -> ());
          (match state.on_close with
           | Some (ctx, cb) -> call_callback ctx cb [||]
           | None -> ());
          Connection_state.remove fd
        end else begin
          if event.readable then begin
            handle_readable state;
            (* Always try to process writes after handling reads *)
            process_writes state
          end;
          if event.writable then process_writes state;
          (* Check if connection is now closed *)
          if Httpun.Server_connection.is_closed state.conn then begin
            state.closed <- true;
            let backend = Lazy.force Event_loop.io_backend in
            Io_backend.remove backend ~fd;
            Event_loop.decr_pending_io ();
            (try Unix.close (fd_of_int fd) with _ -> ());
            (match state.on_close with
             | Some (ctx, cb) -> call_callback ctx cb [||]
             | None -> ());
            Connection_state.remove fd
          end
        end
    | None -> ()
  )

(* Server state *)
module Server_state = struct
  type t = {
    mutable request_handler : (JSC.Context.t * JSC.Object.t) option;
    mutable error_handler : (JSC.Context.t * JSC.Object.t) option;
    mutable close_handler : (JSC.Context.t * JSC.Object.t) option;
  }

  let servers : (int, t) Hashtbl.t = Hashtbl.create (module Int)

  let create () = {
    request_handler = None;
    error_handler = None;
    close_handler = None;
  }

  let find fd = Hashtbl.find servers fd
  let set fd state = Hashtbl.set servers ~key:fd ~data:state

  let remove fd =
    match Hashtbl.find servers fd with
    | Some state ->
        (match state.request_handler with
         | Some (ctx, cb) -> JSC.Value.unprotect ctx cb
         | None -> ());
        (match state.error_handler with
         | Some (ctx, cb) -> JSC.Value.unprotect ctx cb
         | None -> ());
        (match state.close_handler with
         | Some (ctx, cb) -> JSC.Value.unprotect ctx cb
         | None -> ());
        Hashtbl.remove servers fd
    | None -> ()

  let emit_error fd error_msg =
    match Hashtbl.find servers fd with
    | Some state ->
        (match state.error_handler with
         | Some (ctx, cb) ->
             let err = JSC.Object.make ctx in
             JSC.Object.set_property ctx err "message"
               (JSC.Value.make_string ctx error_msg);
             call_callback ctx cb [| err |]
         | None -> ())
    | None -> ()

  let emit_close fd =
    match Hashtbl.find servers fd with
    | Some state ->
        (match state.close_handler with
         | Some (ctx, cb) -> call_callback ctx cb [||]
         | None -> ())
    | None -> ()
end

(* Handle new connection on server socket *)
let handle_server_accept server_fd =
  match Server_state.find server_fd with
  | None -> ()
  | Some server_state ->
      match server_state.request_handler with
      | None -> ()
      | Some (ctx, request_callback) ->
          (try
            let client_sock, _addr = Unix.accept (fd_of_int server_fd) in
            let client_fd = int_of_fd client_sock in
            Unix.set_nonblock client_sock;

            let httpun_request_handler reqd =
              let request = Httpun.Reqd.request reqd in
              let js_req = request_to_js ctx request in
              let js_res = make_response_object ctx reqd in
              call_callback ctx request_callback [| js_req; js_res |]
            in

            let httpun_error_handler ?request:_ error respond =
              let body = respond (Httpun.Headers.of_list ["content-type", "text/plain"]) in
              let msg = match error with
                | `Bad_request -> "Bad Request"
                | `Bad_gateway -> "Bad Gateway"
                | `Internal_server_error -> "Internal Server Error"
                | `Exn exn -> Exn.to_string exn
              in
              Httpun.Body.Writer.write_string body msg;
              Httpun.Body.Writer.close body
            in

            let conn = Httpun.Server_connection.create
                        ~error_handler:httpun_error_handler
                        httpun_request_handler in

            let _state = Connection_state.create client_fd conn in
            Event_loop.incr_pending_io ();

            let backend = Lazy.force Event_loop.io_backend in
            (* Register for read events initially - add write when we have data to send *)
            Io_backend.add backend ~fd:client_fd Io_backend.Read
          with Unix.Unix_error (err, _, _) ->
            let error_msg = Unix.error_message err in
            Stdio.eprintf "Accept error: %s\n%!" error_msg;
            Server_state.emit_error server_fd error_msg)

(* Process all HTTP I/O events - exported for unified dispatcher *)
let process_io_events events =
  Array.iter events ~f:(fun event ->
    let fd = event.Io_backend.fd in
    match Server_state.find fd with
    | Some _ ->
        if event.readable then handle_server_accept fd
    | None ->
        match Connection_state.find fd with
        | Some _ -> process_connection_events [| event |]
        | None -> ()
  )

(* http.createServer([options], [requestListener]) *)
let create_server ctx args =
  Event_loop.init ();

  let request_listener =
    if Array.length args >= 1 && JSC.Object.is_function ctx args.(0) then
      Some args.(0)
    else if Array.length args >= 2 && JSC.Object.is_function ctx args.(1) then
      Some args.(1)
    else None
  in

  let server = JSC.Object.make ctx in
  let server_fd = ref (-1) in

  (* server.listen(port, [host], [callback]) *)
  let listen_fn = JSC.Object.make_function_with_callback ctx (Some "listen")
    (fun ctx args ->
      if Array.length args >= 1 then begin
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
          let fd = int_of_fd sock in
          server_fd := fd;
          Unix.set_nonblock sock;
          Unix.setsockopt sock Unix.SO_REUSEADDR true;

          let addr = Unix.ADDR_INET (Unix.inet_addr_of_string host, port) in
          Unix.bind sock addr;
          Unix.listen sock 128;

          (* Create server state *)
          let state = Server_state.create () in
          (match request_listener with
           | Some cb ->
               JSC.Value.protect ctx cb;
               state.request_handler <- Some (ctx, cb)
           | None -> ());
          Server_state.set fd state;
          Event_loop.incr_pending_io ();

          (* Register with I/O backend *)
          let backend = Lazy.force Event_loop.io_backend in
          Io_backend.add backend ~fd Io_backend.Read;

          (* Call listening callback *)
          (match callback with
           | Some cb -> call_callback ctx cb [||]
           | None -> ())
        with Unix.Unix_error (err, _, _) ->
          let error_msg = Unix.error_message err in
          Stdio.eprintf "HTTP server listen error: %s\n%!" error_msg;
          (* Emit error event if handler is registered *)
          if !server_fd >= 0 then
            Server_state.emit_error !server_fd error_msg
      end;
      server)
  in

  (* server.close([callback]) *)
  let close_fn = JSC.Object.make_function_with_callback ctx (Some "close")
    (fun ctx args ->
      if !server_fd >= 0 then begin
        let fd = !server_fd in
        let backend = Lazy.force Event_loop.io_backend in
        Io_backend.remove backend ~fd;
        Event_loop.decr_pending_io ();
        (try Unix.close (fd_of_int fd) with _ -> ());

        (* Emit close event before removing state *)
        Server_state.emit_close fd;
        Server_state.remove fd;
        server_fd := -1;

        (* Call the close callback argument if provided *)
        if Array.length args >= 1 && JSC.Object.is_function ctx args.(0) then
          call_callback ctx args.(0) [||]
      end;
      server)
  in

  (* server.on(event, callback) *)
  let on_fn = JSC.Object.make_function_with_callback ctx (Some "on")
    (fun ctx args ->
      if Array.length args >= 2 && !server_fd >= 0 then begin
        let event = JSC.Value.to_string ctx args.(0) in
        let callback = args.(1) in
        match Server_state.find !server_fd with
        | Some state ->
            JSC.Value.protect ctx callback;
            (match event with
             | "request" -> state.request_handler <- Some (ctx, callback)
             | "error" -> state.error_handler <- Some (ctx, callback)
             | "close" -> state.close_handler <- Some (ctx, callback)
             | _ -> JSC.Value.unprotect ctx callback)
        | None -> ()
      end;
      server)
  in

  (* server.address() *)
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

(* Register the http module *)
let register ctx =
  let global = JSC.Context.global_object ctx in
  let http = JSC.Object.make ctx in

  let make_fn name callback =
    JSC.Object.make_function_with_callback ctx (Some name) callback
  in

  JSC.Object.set_property ctx http "createServer" (make_fn "createServer" create_server);

  JSC.Object.set_property ctx global "http" http

