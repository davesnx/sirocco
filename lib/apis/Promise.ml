type resolver = JSC.Value.t -> unit
type rejecter = JSC.Value.t -> unit

let make_error ctx code msg =
  let err_obj = JSC.Object.make ctx in
  JSC.Object.set_property ctx err_obj "code" (JSC.Value.make_string ctx code);
  JSC.Object.set_property ctx err_obj "message" (JSC.Value.make_string ctx msg);
  err_obj

(** Create a promise for an async operation. The [operation] function receives
    resolve and reject callbacks. The promise is returned immediately, and the
    operation should call resolve or reject when complete. *)
let make ctx (operation : resolver -> rejecter -> unit) =
  match JSC.Promise.make_deferred ctx with
  | Error exn_value ->
      let exn = JSC.Exception.of_js_value ctx exn_value in
      raise (JSC.Js_exception exn)
  | Ok deferred ->
      (* Protect resolve/reject from GC while the async operation is pending *)
      JSC.Value.protect ctx deferred.resolve;
      JSC.Value.protect ctx deferred.reject;

      let cleanup () =
        JSC.Value.unprotect ctx deferred.resolve;
        JSC.Value.unprotect ctx deferred.reject
      in

      let resolve_cb value =
        let _ = JSC.Promise.resolve ctx deferred value in
        cleanup ()
      in

      let reject_cb reason =
        let _ = JSC.Promise.reject ctx deferred reason in
        cleanup ()
      in

      operation resolve_cb reject_cb;

      deferred.promise

(** Wrap an async operation that might throw OCaml exceptions *)
let make_safe ctx operation =
  make ctx (fun resolve reject ->
      try operation resolve reject
      with exn ->
        let error_msg = Exn.to_string exn in
        let error_obj = make_error ctx "ERR_INTERNAL" error_msg in
        reject error_obj)

let resolved ctx value =
  match JSC.Promise.make_deferred ctx with
  | Error _ -> JSC.Value.make_undefined ctx
  | Ok deferred ->
      let _ = JSC.Promise.resolve ctx deferred value in
      deferred.promise

let rejected ctx reason =
  match JSC.Promise.make_deferred ctx with
  | Error _ -> JSC.Value.make_undefined ctx
  | Ok deferred ->
      let _ = JSC.Promise.reject ctx deferred reason in
      deferred.promise
