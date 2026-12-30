[@@@ocaml.warning "-32-33-69"]

(** Bytecode virtual machine — Phase 4 implementation.

    See {!Vm} for documentation. *)

open Engine_value
open Engine_bytecode

(* ══════════════════════════════════════════════════════════════════════════
   {1 Execution Context}
   ══════════════════════════════════════════════════════════════════════════ *)

type native_fn =
  context -> this:Value.t -> args:Value.t array -> (Value.t, Value.t) Result.t

and context = {
  global_object : Js_object.t;
  global_env : Environment.t;
  intrinsics : Engine_builtins.Intrinsics.t;
  mutable dynamic_import_handler :
    (context ->
    referrer:string ->
    specifier:string ->
    (Value.t, Value.t) Result.t)
    option;
      (** Optional handler for dynamic import(). Set by the module executor to
          enable synchronous module loading from import() expressions. *)
}

exception Js_throw of Value.t
(** Internal OCaml exception used to implement JS throw. Declared early so
    native function wrappers can use it. *)

let create_context () =
  let global_obj = Js_object.create () in
  (* Create error thrower callbacks — these need Js_throw which is now defined *)
  let make_error_with_proto proto kind message =
    let err_obj = Js_object.create_with_proto (Value.Object proto) in
    err_obj.internal <-
      Error
        {
          err_message = Js_string.of_string message;
          err_stack = kind ^ ": " ^ message;
        };
    Js_object.set_property_with_flags err_obj "message"
      (Value.String (Js_string.of_string message))
      (Property.make_flags ~writable:true ~enumerable:false ~configurable:true);
    Js_object.set_property_with_flags err_obj "stack"
      (Value.String (Js_string.of_string (kind ^ ": " ^ message)))
      (Property.make_flags ~writable:true ~enumerable:false ~configurable:true);
    Value.Object err_obj
  in
  (* We need a pre-initialization thrower that creates bare error objects
     (no prototype chain yet). The intrinsics init will use this. *)
  let thrower : Engine_builtins.Builtin_types.error_thrower =
    {
      throw_type_error =
        (fun msg -> make_error_with_proto (Js_object.create ()) "TypeError" msg);
      throw_range_error =
        (fun msg ->
          make_error_with_proto (Js_object.create ()) "RangeError" msg);
      throw_reference_error =
        (fun msg ->
          make_error_with_proto (Js_object.create ()) "ReferenceError" msg);
    }
  in
  let intrinsics = Engine_builtins.Intrinsics.initialize thrower in
  (* Now fix the global object to have Object.prototype as its [[Prototype]] *)
  global_obj.prototype <- Value.Object intrinsics.object_prototype;
  (* Register all builtins on the global object *)
  Engine_builtins.Intrinsics.register_globals intrinsics ~thrower
    ~function_prototype:intrinsics.function_prototype global_obj;
  let global_env = Environment.create_global_env global_obj in
  let ctx =
    {
      global_object = global_obj;
      global_env;
      intrinsics;
      dynamic_import_handler = None;
    }
  in
  (* Now fix the thrower to use proper error prototypes *)
  (* Note: the builtins were initialized with a temporary thrower.
     Native builtins that throw during initialization use that temporary.
     After this point, all errors created by the VM use the real intrinsics. *)
  ctx

let global_object ctx = ctx.global_object
let intrinsics ctx = ctx.intrinsics

let set_dynamic_import_handler ctx handler =
  ctx.dynamic_import_handler <- Some handler

(* make_native_obj removed — was unused. Native functions are now registered
   via register_global/register_on_object which properly pass the context. *)

let register_global ctx name fn =
  let obj =
    Js_object.create_function ~name ~length:0 (fun this args ->
        match fn ctx ~this ~args with
        | Ok v -> v
        | Error e -> raise (Js_throw e))
  in
  Js_object.set_property ctx.global_object name (Value.Object obj)

let register_on_object ctx obj name fn =
  let func_obj =
    Js_object.create_function ~name ~length:0 (fun this args ->
        match fn ctx ~this ~args with
        | Ok v -> v
        | Error e -> raise (Js_throw e))
  in
  Js_object.set_property obj name (Value.Object func_obj)

(** Register a native function with specific length on an object. *)
let register_on_object_with_length ctx obj name ~length fn =
  let func_obj =
    Js_object.create_function ~name ~length (fun this args ->
        match fn ctx ~this ~args with
        | Ok v -> v
        | Error e -> raise (Js_throw e))
  in
  Js_object.set_property obj name (Value.Object func_obj)

(* ══════════════════════════════════════════════════════════════════════════
   {1 Runtime Errors}
   ══════════════════════════════════════════════════════════════════════════ *)

let make_error ctx kind message =
  let proto =
    match kind with
    | "TypeError" -> ctx.intrinsics.type_error_prototype
    | "RangeError" -> ctx.intrinsics.range_error_prototype
    | "ReferenceError" -> ctx.intrinsics.reference_error_prototype
    | "SyntaxError" -> ctx.intrinsics.syntax_error_prototype
    | _ -> ctx.intrinsics.error_prototype
  in
  let err_obj = Js_object.create_with_proto (Value.Object proto) in
  err_obj.internal <-
    Error
      {
        err_message = Js_string.of_string message;
        err_stack = kind ^ ": " ^ message;
      };
  Js_object.set_property_with_flags err_obj "message"
    (Value.String (Js_string.of_string message))
    (Property.make_flags ~writable:true ~enumerable:false ~configurable:true);
  Js_object.set_property_with_flags err_obj "stack"
    (Value.String (Js_string.of_string (kind ^ ": " ^ message)))
    (Property.make_flags ~writable:true ~enumerable:false ~configurable:true);
  Value.Object err_obj

let type_error ctx msg = make_error ctx "TypeError" msg
let reference_error ctx msg = make_error ctx "ReferenceError" msg
let range_error ctx msg = make_error ctx "RangeError" msg

(* ══════════════════════════════════════════════════════════════════════════
   {1 Type Conversions — ES2024 §7.1}
   ══════════════════════════════════════════════════════════════════════════ *)

(** ES2024 7.1.2 — ToBoolean (never throws). *)
let to_boolean = Value.to_boolean

(** ES2024 7.1.4 — ToNumber. *)
let rec to_number ctx v =
  match (v : Value.t) with
  | Undefined -> Ok Float.nan
  | Null -> Ok 0.0
  | Boolean true -> Ok 1.0
  | Boolean false -> Ok 0.0
  | Int i -> Ok (Float.of_int i)
  | Float f -> Ok f
  | String s -> Ok (Js_string.to_number s)
  | BigInt _ ->
      Error (type_error ctx "Cannot convert a BigInt value to a number")
  | Symbol _ ->
      Error (type_error ctx "Cannot convert a Symbol value to a number")
  | Object _ -> (
      (* ToPrimitive(hint: number) — simplified: call valueOf then toString *)
      let obj = match v with Object o -> o | _ -> assert false in
      let vo = Js_object.get_property obj "valueOf" in
      match vo with
      | Object fn_obj when Value.is_callable (Value.Object fn_obj) ->
          let prim =
            match fn_obj.internal with
            | Function { fn_native = Some { nf_callback; _ }; _ } ->
                nf_callback v [||]
            | _ -> v
          in
          to_number ctx prim
      | _ -> (
          let ts = Js_object.get_property obj "toString" in
          match ts with
          | Object fn_obj when Value.is_callable (Value.Object fn_obj) ->
              let prim =
                match fn_obj.internal with
                | Function { fn_native = Some { nf_callback; _ }; _ } ->
                    nf_callback v [||]
                | _ -> Value.String (Js_string.of_string "[object Object]")
              in
              to_number ctx prim
          | _ -> Ok Float.nan))

(** ES2024 7.1.12 — ToString. *)
let rec to_string ctx v =
  match (v : Value.t) with
  | Undefined -> Ok (Js_string.of_string "undefined")
  | Null -> Ok (Js_string.of_string "null")
  | Boolean true -> Ok (Js_string.of_string "true")
  | Boolean false -> Ok (Js_string.of_string "false")
  | Int i -> Ok (Js_string.of_string (Int.to_string i))
  | Float f ->
      let s =
        if Float.is_nan f then "NaN"
        else if Float.is_inf f then
          if Float.( > ) f 0.0 then "Infinity" else "-Infinity"
        else
          (* Use JS-compatible number formatting *)
          let i = Float.to_int f in
          if Float.equal (Float.of_int i) f then Int.to_string i
          else Printf.sprintf "%.17g" f
      in
      Ok (Js_string.of_string s)
  | String s -> Ok s
  | Symbol _ ->
      Error (type_error ctx "Cannot convert a Symbol value to a string")
  | BigInt z -> Ok (Js_string.of_string (Z.to_string z))
  | Object _ -> (
      (* ToPrimitive(hint: string) then ToString *)
      let obj = match v with Object o -> o | _ -> assert false in
      let ts = Js_object.get_property obj "toString" in
      match ts with
      | Object fn_obj when Value.is_callable (Value.Object fn_obj) ->
          let prim =
            match fn_obj.internal with
            | Function { fn_native = Some { nf_callback; _ }; _ } ->
                nf_callback v [||]
            | _ -> Value.String (Js_string.of_string "[object Object]")
          in
          to_string ctx prim
      | _ -> Ok (Js_string.of_string "[object Object]"))

(** ES2024 7.1.5 — ToInt32 (for bitwise ops). *)
let to_int32 ctx v =
  match to_number ctx v with
  | Error e -> Error e
  | Ok f ->
      if Float.is_nan f || Float.is_inf f || Float.equal f 0.0 then Ok 0l
      else
        let n = Float.of_int (Float.to_int f) in
        Ok (Int32.of_float n)

(* ══════════════════════════════════════════════════════════════════════════
   {1 Abstract Operations}
   ══════════════════════════════════════════════════════════════════════════ *)

(** The Addition Operator — ES2024 §13.15.3. *)
let add_values ctx l r =
  match ((l : Value.t), (r : Value.t)) with
  | String sl, String sr -> Ok (Value.String (Js_string.concat sl sr))
  | String sl, _ -> (
      match to_string ctx r with
      | Ok sr -> Ok (Value.String (Js_string.concat sl sr))
      | Error e -> Error e)
  | _, String sr -> (
      match to_string ctx l with
      | Ok sl -> Ok (Value.String (Js_string.concat sl sr))
      | Error e -> Error e)
  | _ -> (
      match (to_number ctx l, to_number ctx r) with
      | Ok nl, Ok nr -> Ok (Value.number (nl +. nr))
      | Error e, _ | _, Error e -> Error e)

(** Binary arithmetic helper. *)
let arith_op ctx op l r =
  match (to_number ctx l, to_number ctx r) with
  | Ok nl, Ok nr -> Ok (Value.number (op nl nr))
  | Error e, _ | _, Error e -> Error e

(** Binary bitwise op helper. *)
let bitwise_op ctx op l r =
  match (to_number ctx l, to_number ctx r) with
  | Ok nl, Ok nr ->
      let li = Int32.to_int_exn (Int32.of_float nl) in
      let ri = Int32.to_int_exn (Int32.of_float nr) in
      Ok (Value.number (Float.of_int (op li ri)))
  | Error e, _ | _, Error e -> Error e

let[@inline] safe_int_add a b =
  if (b > 0 && a > Stdlib.max_int - b) || (b < 0 && a < Stdlib.min_int - b) then
    None
  else Some (a + b)

let[@inline] safe_int_sub a b =
  if (b > 0 && a < Stdlib.min_int + b) || (b < 0 && a > Stdlib.max_int + b) then
    None
  else Some (a - b)

let[@inline] maybe_array_index_string (s : string) =
  let len = String.length s in
  len > 0
  &&
  let c = String.get s 0 in
  Char.(c >= '0' && c <= '9')

let[@inline] key_of_dynamic_value (v : Value.t) =
  match v with
  | Value.String s ->
      let raw = Js_string.to_string s in
      if maybe_array_index_string raw then Property.key_of_string raw
      else Property.key_string raw
  | Value.Int i -> Property.Key_index i
  | Value.Float f ->
      let i = Float.to_int f in
      if Float.equal (Float.of_int i) f then Property.Key_index i
      else Property.key_string (Printf.sprintf "%g" f)
  | _ -> Property.key_string "undefined"

(** Abstract Relational Comparison — ES2024 §7.2.14. *)
let less_than ctx l r =
  match ((l : Value.t), (r : Value.t)) with
  | String sl, String sr ->
      let c = Js_string.compare sl sr in
      Ok (if c < 0 then Value.Boolean true else Value.Boolean false)
  | _ -> (
      match (to_number ctx l, to_number ctx r) with
      | Ok nl, Ok nr -> Ok (Value.Boolean Float.(nl < nr))
      | Error e, _ | _, Error e -> Error e)

(* ══════════════════════════════════════════════════════════════════════════
   {1 Stack Frame}
   ══════════════════════════════════════════════════════════════════════════ *)

type frame = {
  func : Bytecode_function.t;
  arg_base : int;
  num_params : int;
  registers : Value.t array;
  named_key_cache : Property.key option array;
  constant_value_cache : Value.t option array;
  global_load_ic : global_load_ic option array;
  named_get_ic : named_get_ic option array;
  named_set_ic : named_set_ic option array;
  dynamic_get_ic : dynamic_get_ic option array;
  mutable pc : int;  (** Program counter (byte offset into bytecode). *)
  mutable instruction_pc : int;
      (** PC at the start of the current instruction (before decoding). Used by
          exception handler lookup since [pc] may have been advanced. *)
  mutable scope : Value.environment option;
  this_value : Value.t;
}
(** A stack frame represents one function activation. *)

and function_caches = {
  fc_named_key_cache : Property.key option array;
  fc_constant_value_cache : Value.t option array;
  fc_global_load_ic : global_load_ic option array;
  fc_named_get_ic : named_get_ic option array;
  fc_named_set_ic : named_set_ic option array;
  fc_dynamic_get_ic : dynamic_get_ic option array;
  mutable fc_register_pool : Value.t array list;
}

and named_get_ic = {
  mutable ic_obj : Value.obj;
  mutable ic_version : int;
  mutable ic_entry : Value.property_entry;
  mutable ic_proto : Value.obj option;
  mutable ic_proto_version : int;
}

and global_load_ic = {
  mutable gl_entry : Value.property_entry option;
  mutable gl_miss : bool;
}

and named_set_ic = { mutable sic_obj : Value.obj; mutable sic_version : int }

and dynamic_get_ic = {
  mutable dg_obj : Value.obj;
  mutable dg_version : int;
  mutable dg_key : dynamic_key;
  mutable dg_entry : Value.property_entry;
}

and dynamic_key = DKey_string of Js_string.t

(** Maximum call stack depth. *)
let max_call_depth = 10_000

let function_cache_tbl : (Bytecode_function.t, function_caches) Hashtbl.t =
  Hashtbl.Poly.create ()

let get_or_create_function_caches (func : Bytecode_function.t) : function_caches
    =
  match Hashtbl.find function_cache_tbl func with
  | Some caches -> caches
  | None ->
      let constant_len = Constant_table.length func.constant_table in
      let bytecode_len = Bytes.length func.bytecode in
      let caches =
        {
          fc_named_key_cache = Array.create ~len:constant_len None;
          fc_constant_value_cache = Array.create ~len:constant_len None;
          fc_global_load_ic = Array.create ~len:constant_len None;
          fc_named_get_ic = Array.create ~len:bytecode_len None;
          fc_named_set_ic = Array.create ~len:bytecode_len None;
          fc_dynamic_get_ic = Array.create ~len:bytecode_len None;
          fc_register_pool = [];
        }
      in
      Hashtbl.set function_cache_tbl ~key:func ~data:caches;
      caches

let last_cache_func : Bytecode_function.t option ref = ref None
let last_cache_data : function_caches option ref = ref None

let get_function_caches (func : Bytecode_function.t) : function_caches =
  match (!last_cache_func, !last_cache_data) with
  | Some f, Some c when phys_equal f func -> c
  | _ ->
      let c = get_or_create_function_caches func in
      last_cache_func := Some func;
      last_cache_data := Some c;
      c

(* ══════════════════════════════════════════════════════════════════════════
   {1 Bytecode Decoding}
   ══════════════════════════════════════════════════════════════════════════ *)

(** Read an unsigned operand of the given width from bytecode at offset. Returns
    the value and advances the offset reference. *)
let[@inline] read_unsigned (bc : bytes) (pc : int ref) width =
  match (width : Instruction.width) with
  | Narrow ->
      let v = Char.to_int (Bytes.get bc !pc) in
      pc := !pc + 1;
      v
  | Wide ->
      let lo = Char.to_int (Bytes.get bc !pc) in
      let hi = Char.to_int (Bytes.get bc (!pc + 1)) in
      pc := !pc + 2;
      lo lor (hi lsl 8)
  | ExtraWide ->
      let b0 = Char.to_int (Bytes.get bc !pc) in
      let b1 = Char.to_int (Bytes.get bc (!pc + 1)) in
      let b2 = Char.to_int (Bytes.get bc (!pc + 2)) in
      let b3 = Char.to_int (Bytes.get bc (!pc + 3)) in
      pc := !pc + 4;
      b0 lor (b1 lsl 8) lor (b2 lsl 16) lor (b3 lsl 24)

(** Read a signed operand (for registers and signed immediates). *)
let[@inline] read_signed bc pc width =
  let v = read_unsigned bc pc width in
  match width with
  | Narrow -> if v > 127 then v - 256 else v
  | Wide -> if v > 32767 then v - 65536 else v
  | ExtraWide -> if v > 0x7FFFFFFF then v - 0x1_0000_0000 else v

let[@inline] load_scope_depth0 scope index =
  match scope with
  | Some (Value.Env_declarative de) ->
      if index < Array.length de.de_slots then de.de_slots.(index)
      else Value.Undefined
  | Some (Value.Env_function fe) ->
      let slots = fe.fe_declarative.de_slots in
      if index < Array.length slots then slots.(index) else Value.Undefined
  | Some (Value.Env_global ge) ->
      let slots = ge.ge_declarative_record.de_slots in
      if index < Array.length slots then slots.(index) else Value.Undefined
  | Some (Value.Env_module me) ->
      let slots = me.me_declarative.de_slots in
      if index < Array.length slots then slots.(index) else Value.Undefined
  | Some (Value.Env_object _) | None -> Value.Undefined

let[@inline] reg_slot_index (frame : frame) (reg : int) : int option =
  if reg < 0 then Some (-1 - reg)
  else if reg >= Instruction.first_argument then
    let i = reg - Instruction.first_argument in
    if i < frame.num_params && i + frame.arg_base >= 0 then
      Some (frame.arg_base + i)
    else None
  else None

(* ══════════════════════════════════════════════════════════════════════════
   {1 Register Access}
   ══════════════════════════════════════════════════════════════════════════ *)

(** Get a register's value from a frame. Handles local, argument, this, scope,
    and closure registers. Inlined for performance — locals (the common case)
    are a direct array access with no allocation. *)
let[@inline] get_reg (frame : frame) (reg : int) : Value.t =
  if reg < 0 then frame.registers.(-1 - reg)
  else if reg >= Instruction.first_argument then
    let i = reg - Instruction.first_argument in
    if i < frame.num_params && i + frame.arg_base >= 0 then
      frame.registers.(frame.arg_base + i)
    else Value.Undefined
  else if reg = Instruction.this_register then frame.this_value
  else Value.Undefined

(** Set a register's value. Inlined local path for zero-alloc fast path. *)
let[@inline] set_reg (frame : frame) (reg : int) (v : Value.t) : unit =
  let set_slot i = frame.registers.(i) <- v in
  if reg < 0 then set_slot (-1 - reg)
  else if reg >= Instruction.first_argument then
    let i = reg - Instruction.first_argument in
    if i < frame.num_params && i + frame.arg_base >= 0 then
      set_slot (frame.arg_base + i)
    else ()
  else ()

let[@inline] set_reg_int (frame : frame) (reg : int) (n : int) : unit =
  set_reg frame reg (Value.int n)

let[@inline] set_reg_float (frame : frame) (reg : int) (f : float) : unit =
  set_reg frame reg (Value.Float f)

let[@inline] set_reg_number (frame : frame) (reg : int) (f : float) : unit =
  set_reg frame reg (Value.number f)

let[@inline] copy_reg (frame : frame) (dst : int) (src : int) : unit =
  set_reg frame dst (get_reg frame src)

let[@inline] get_reg_number_cached (frame : frame) (reg : int) : float option =
  ignore frame;
  ignore reg;
  None

let[@inline] prepend_args_opt (bound : Value.t array) (args : Value.t array) :
    Value.t array =
  let bound_len = Array.length bound in
  let args_len = Array.length args in
  if bound_len = 0 then args
  else if args_len = 0 then bound
  else
    let combined = Array.create ~len:(bound_len + args_len) Value.Undefined in
    Stdlib.Array.blit bound 0 combined 0 bound_len;
    Stdlib.Array.blit args 0 combined bound_len args_len;
    combined

(** Get consecutive register values (for call arguments). *)
let get_regs frame first_reg count =
  match count with
  | 0 -> [||]
  | 1 -> [| get_reg frame first_reg |]
  | 2 ->
      [|
        get_reg frame first_reg;
        get_reg frame (Instruction.consecutive_local first_reg 1);
      |]
  | 3 ->
      [|
        get_reg frame first_reg;
        get_reg frame (Instruction.consecutive_local first_reg 1);
        get_reg frame (Instruction.consecutive_local first_reg 2);
      |]
  | _ ->
      if first_reg < 0 then (
        (* Fast path: consecutive local regs map to contiguous array slots. *)
        let args = Array.create ~len:count Value.Undefined in
        let start = -1 - first_reg in
        for i = 0 to count - 1 do
          args.(i) <- frame.registers.(start + i)
        done;
        args)
      else
        let args = Array.create ~len:count Value.Undefined in
        for i = 0 to count - 1 do
          args.(i) <- get_reg frame (Instruction.consecutive_local first_reg i)
        done;
        args

(* ══════════════════════════════════════════════════════════════════════════
   {1 Execution Profiling}
   ══════════════════════════════════════════════════════════════════════════ *)

type profile_data = {
  instruction_counts : int array;
      (** Per-opcode execution count. Indexed by opcode int value. *)
  mutable total_instructions : int;
  mutable function_calls : int;
  mutable property_lookups : int;
  mutable gc_minor_before : int;
  mutable gc_major_before : int;
}

let create_profile () =
  let gc = Stdlib.Gc.stat () in
  {
    instruction_counts = Array.create ~len:Instruction.num_opcodes 0;
    total_instructions = 0;
    function_calls = 0;
    property_lookups = 0;
    gc_minor_before = gc.minor_collections;
    gc_major_before = gc.major_collections;
  }

(** Global mutable profile slot. Set to Some to enable profiling. *)
let active_profile : profile_data option ref = ref None

let[@inline] bump_function_calls () =
  match !active_profile with
  | Some p -> p.function_calls <- p.function_calls + 1
  | None -> ()

let enable_profiling () =
  let p = create_profile () in
  active_profile := Some p;
  p

let disable_profiling () = active_profile := None

let get_profile_report (p : profile_data) =
  let gc = Stdlib.Gc.stat () in
  let gc_minor = gc.minor_collections - p.gc_minor_before in
  let gc_major = gc.major_collections - p.gc_major_before in
  let buf = Buffer.create 2048 in
  Buffer.add_string buf "\n=== Engine Profile ===\n";
  Buffer.add_string buf
    (Printf.sprintf "Instructions executed:   %s\n"
       (let n = p.total_instructions in
        if n >= 1_000_000 then
          Printf.sprintf "%d (%d.%dM)" n (n / 1_000_000)
            (Int.rem n 1_000_000 / 100_000)
        else if n >= 1_000 then Printf.sprintf "%d (%dK)" n (n / 1_000)
        else Printf.sprintf "%d" n));
  (* Sort opcodes by count descending, show top 15 *)
  let entries = ref [] in
  Array.iteri p.instruction_counts ~f:(fun i count ->
      if count > 0 then
        entries := (Instruction.int_to_opcode i, count) :: !entries);
  let sorted =
    List.sort !entries ~compare:(fun (_, a) (_, b) -> Int.compare b a)
  in
  let top = List.take sorted 15 in
  List.iter top ~f:(fun (op, count) ->
      let pct =
        Float.of_int count /. Float.of_int p.total_instructions *. 100.0
      in
      Buffer.add_string buf
        (Printf.sprintf "  %-24s %10d (%5.1f%%)\n"
           (Instruction.opcode_name op)
           count pct));
  if List.length sorted > 15 then
    Buffer.add_string buf
      (Printf.sprintf "  ... and %d more opcodes\n" (List.length sorted - 15));
  Buffer.add_string buf
    (Printf.sprintf "Function calls:          %d\n" p.function_calls);
  Buffer.add_string buf
    (Printf.sprintf "Property lookups:        %d\n" p.property_lookups);
  Buffer.add_string buf
    (Printf.sprintf "GC collections:          %d\n" (gc_minor + gc_major));
  Buffer.add_string buf
    (Printf.sprintf "  Minor:                 %d\n" gc_minor);
  Buffer.add_string buf
    (Printf.sprintf "  Major:                 %d\n" gc_major);
  Buffer.contents buf

(* ══════════════════════════════════════════════════════════════════════════
   {1 Dispatch Loop}
   ══════════════════════════════════════════════════════════════════════════ *)

(** Execution result *)
type exec_result =
  | RNormal of Value.t  (** Normal completion. *)
  | RThrow of Value.t  (** Exception thrown. *)

type vm_state = {
  ctx : context;
  program : Bytecode_function.program;
  mutable call_depth : int;
}

(** Create a fresh frame for a bytecode function. *)
let create_frame (func : Bytecode_function.t) ~this ~scope ~args =
  let num_regs = func.num_registers in
  let num_params = func.num_parameters in
  let total_slots = num_regs + num_params in
  let caches = get_function_caches func in
  let registers =
    match caches.fc_register_pool with
    | arr :: rest when Array.length arr = total_slots ->
        caches.fc_register_pool <- rest;
        Stdlib.Array.fill arr 0 total_slots Value.Undefined;
        arr
    | _ -> Array.create ~len:total_slots Value.Undefined
  in
  (* Fill argument slots at the end of the array *)
  let arg_base = num_regs in
  Array.iteri args ~f:(fun i v ->
      if i < num_params then
        let slot = arg_base + i in
        registers.(slot) <- v);
  {
    func;
    arg_base;
    num_params;
    registers;
    named_key_cache = caches.fc_named_key_cache;
    constant_value_cache = caches.fc_constant_value_cache;
    global_load_ic = caches.fc_global_load_ic;
    named_get_ic = caches.fc_named_get_ic;
    named_set_ic = caches.fc_named_set_ic;
    dynamic_get_ic = caches.fc_dynamic_get_ic;
    pc = 0;
    instruction_pc = 0;
    scope;
    this_value = this;
  }

let create_frame1 (func : Bytecode_function.t) ~this ~scope ~(arg1 : Value.t) =
  let num_regs = func.num_registers in
  let num_params = func.num_parameters in
  let total_slots = num_regs + num_params in
  let caches = get_function_caches func in
  let registers =
    match caches.fc_register_pool with
    | arr :: rest when Array.length arr = total_slots ->
        caches.fc_register_pool <- rest;
        Stdlib.Array.fill arr 0 total_slots Value.Undefined;
        arr
    | _ -> Array.create ~len:total_slots Value.Undefined
  in
  let arg_base = num_regs in
  if num_params > 0 then registers.(arg_base) <- arg1;
  {
    func;
    arg_base;
    num_params;
    registers;
    named_key_cache = caches.fc_named_key_cache;
    constant_value_cache = caches.fc_constant_value_cache;
    global_load_ic = caches.fc_global_load_ic;
    named_get_ic = caches.fc_named_get_ic;
    named_set_ic = caches.fc_named_set_ic;
    dynamic_get_ic = caches.fc_dynamic_get_ic;
    pc = 0;
    instruction_pc = 0;
    scope;
    this_value = this;
  }

let release_frame (frame : frame) : unit =
  let caches = get_function_caches frame.func in
  if List.length caches.fc_register_pool < 32 then
    caches.fc_register_pool <- frame.registers :: caches.fc_register_pool

(** Main dispatch loop. Decodes and executes instructions until Ret or error.
    When a [Js_throw] exception occurs, the handler table for the current
    function is consulted. If a matching handler is found, execution resumes at
    the handler offset; otherwise the exception propagates to the caller. *)
let rec dispatch (vm : vm_state) (frame : frame) : exec_result =
  try dispatch_inner vm frame
  with Js_throw exn_val -> (
    (* Search the current function's exception handler table using the
       instruction PC saved before the instruction was executed. *)
    match
      Exception_handlers.find_handler frame.func.exception_handlers
        frame.instruction_pc
    with
    | Some handler ->
        (* Store exception value in the error register, if any *)
        (match handler.error_register with
        | Some reg -> set_reg frame reg exn_val
        | None -> ());
        (* Jump to the handler offset and continue dispatching *)
        frame.pc <- handler.handler_offset;
        dispatch vm frame
    | None ->
        (* No handler in this function — propagate as exec_result *)
        RThrow exn_val)

and dispatch_inner (vm : vm_state) (frame : frame) : exec_result =
  let bc = frame.func.bytecode in
  let ct = frame.func.constant_table in
  if frame.pc >= Bytes.length bc then RNormal Value.Undefined
  else (
    (* Save the instruction PC before decoding — used by the exception handler
       in [dispatch] to determine which handler range covers this instruction. *)
    frame.instruction_pc <- frame.pc;
    (* Read opcode, handling width prefix *)
    let byte = Char.to_int (Bytes.get bc frame.pc) in
    let width, opcode_pc =
      if byte = Instruction.opcode_to_int Instruction.WidePrefix then
        (Instruction.Wide, frame.pc + 1)
      else if byte = Instruction.opcode_to_int Instruction.ExtraWidePrefix then
        (Instruction.ExtraWide, frame.pc + 1)
      else (Instruction.Narrow, frame.pc)
    in
    let opcode_byte = Char.to_int (Bytes.get bc opcode_pc) in
    let opcode = Instruction.int_to_opcode opcode_byte in
    (* Profiling: count instruction if profiling is active *)
    (match !active_profile with
    | Some p ->
        p.instruction_counts.(opcode_byte) <-
          p.instruction_counts.(opcode_byte) + 1;
        p.total_instructions <- p.total_instructions + 1
    | None -> ());
    let pc = ref (opcode_pc + 1) in
    (* Helper: read a register operand *)
    let rd () = read_signed bc pc width in
    (* Helper: read unsigned operand *)
    let ru () = read_unsigned bc pc width in
    (* Helper: get or memoize Key_string for constant index *)
    let named_key ci =
      match frame.named_key_cache.(ci) with
      | Some k -> k
      | None ->
          let k =
            match Constant_table.get ct ci with
            | CString s -> Property.key_string s
            | _ -> Property.key_string ""
          in
          frame.named_key_cache.(ci) <- Some k;
          k
    in
    (* Helper: get or memoize boxed constant value for LoadConstant *)
    let const_value ci =
      match frame.constant_value_cache.(ci) with
      | Some v -> v
      | None ->
          let v =
            match Constant_table.get ct ci with
            | CNumber f -> Value.number f
            | CString s -> Value.String (Js_string.of_string s)
            | _ -> Value.Undefined
          in
          frame.constant_value_cache.(ci) <- Some v;
          v
    in
    (* After reading operands, update frame PC *)
    let advance () = frame.pc <- !pc in
    let continue () =
      advance ();
      dispatch_inner vm frame
    in
    (* Dispatch on opcode *)
    match opcode with
    (* ── Loads ── *)
    | Mov ->
        let dst = rd () in
        let src = rd () in
        if dst <> src then copy_reg frame dst src;
        continue ()
    | LoadImmediate ->
        let dst = rd () in
        let imm = read_signed bc pc width in
        set_reg_int frame dst imm;
        continue ()
    | LoadConstant ->
        let dst = rd () in
        let ci = ru () in
        let v = const_value ci in
        (match v with
        | Int n -> set_reg_int frame dst n
        | Float f -> set_reg_float frame dst f
        | _ -> set_reg frame dst v);
        continue ()
    | LoadUndefined ->
        let dst = rd () in
        set_reg frame dst Value.Undefined;
        continue ()
    | LoadNull ->
        let dst = rd () in
        set_reg frame dst Value.Null;
        continue ()
    | LoadEmpty ->
        let dst = rd () in
        set_reg frame dst Value.Undefined;
        continue ()
    | LoadTrue ->
        let dst = rd () in
        set_reg frame dst (Value.Boolean true);
        continue ()
    | LoadFalse ->
        let dst = rd () in
        set_reg frame dst (Value.Boolean false);
        continue ()
    (* ── Global access ── *)
    | LoadGlobal -> (
        let dst = rd () in
        let ci = ru () in
        let global_obj = vm.ctx.global_object in
        match frame.global_load_ic.(ci) with
        | Some ic -> (
            if ic.gl_miss then (
              set_reg frame dst Value.Undefined;
              continue ())
            else
              match ic.gl_entry with
              | Some (DataProperty { pe_value; _ }) ->
                  set_reg frame dst pe_value;
                  continue ()
              | _ ->
                  frame.global_load_ic.(ci) <- None;
                  set_reg frame dst Value.Undefined;
                  continue ())
        | _ ->
            let pkey = named_key ci in
            (* Global fast path: own string-keyed property lookup first. *)
            let v =
              match Property_map.get global_obj.properties pkey with
              | Some (DataProperty _ as entry) ->
                  let pe_value =
                    match entry with
                    | DataProperty e -> e.pe_value
                    | _ -> assert false
                  in
                  frame.global_load_ic.(ci) <-
                    Some { gl_entry = Some entry; gl_miss = false };
                  pe_value
              | Some (AccessorProperty _) ->
                  frame.global_load_ic.(ci) <-
                    Some { gl_entry = None; gl_miss = true };
                  Value.Undefined
              | None -> (
                  (* Prototype-chain fallback (not IC'd unless hard miss). *)
                  match
                    Js_object.walk_proto_chain_entry_string global_obj pkey
                  with
                  | Some (DataProperty { pe_value; _ }) -> pe_value
                  | _ ->
                      frame.global_load_ic.(ci) <-
                        Some { gl_entry = None; gl_miss = true };
                      Value.Undefined)
            in
            set_reg frame dst v;
            continue ())
    | LoadGlobalOrUnresolved -> (
        let dst = rd () in
        let ci = ru () in
        let global_obj = vm.ctx.global_object in
        match frame.global_load_ic.(ci) with
        | Some ic -> (
            if ic.gl_miss then (
              set_reg frame dst Value.Undefined;
              continue ())
            else
              match ic.gl_entry with
              | Some (DataProperty { pe_value; _ }) ->
                  set_reg frame dst pe_value;
                  continue ()
              | _ ->
                  frame.global_load_ic.(ci) <- None;
                  set_reg frame dst Value.Undefined;
                  continue ())
        | _ ->
            let pkey = named_key ci in
            let v =
              match Property_map.get global_obj.properties pkey with
              | Some (DataProperty _ as entry) ->
                  let pe_value =
                    match entry with
                    | DataProperty e -> e.pe_value
                    | _ -> assert false
                  in
                  frame.global_load_ic.(ci) <-
                    Some { gl_entry = Some entry; gl_miss = false };
                  pe_value
              | Some (AccessorProperty _) ->
                  frame.global_load_ic.(ci) <-
                    Some { gl_entry = None; gl_miss = true };
                  Value.Undefined
              | None -> (
                  match
                    Js_object.walk_proto_chain_entry_string global_obj pkey
                  with
                  | Some (DataProperty { pe_value; _ }) -> pe_value
                  | _ ->
                      frame.global_load_ic.(ci) <-
                        Some { gl_entry = None; gl_miss = true };
                      Value.Undefined)
            in
            set_reg frame dst v;
            continue ())
    | StoreGlobal -> (
        let src = rd () in
        let ci = ru () in
        let global_obj = vm.ctx.global_object in
        let v = get_reg frame src in
        match frame.global_load_ic.(ci) with
        | Some ic -> (
            if ic.gl_miss then (
              let pkey = named_key ci in
              Js_object.set_by_key global_obj pkey v;
              frame.global_load_ic.(ci) <-
                (match Property_map.get global_obj.properties pkey with
                | Some (DataProperty _ as entry) ->
                    Some { gl_entry = Some entry; gl_miss = false }
                | _ -> Some { gl_entry = None; gl_miss = true });
              continue ())
            else
              match ic.gl_entry with
              | Some (DataProperty entry)
                when Property.is_writable entry.pe_flags ->
                  (* Monomorphic fast path: mutate cached own data entry directly. *)
                  entry.pe_value <- v;
                  continue ()
              | _ ->
                  let pkey = named_key ci in
                  Js_object.set_by_key global_obj pkey v;
                  frame.global_load_ic.(ci) <-
                    (match Property_map.get global_obj.properties pkey with
                    | Some (DataProperty _ as entry) ->
                        Some { gl_entry = Some entry; gl_miss = false }
                    | _ -> Some { gl_entry = None; gl_miss = true });
                  continue ())
        | _ ->
            let pkey = named_key ci in
            Js_object.set_by_key global_obj pkey v;
            frame.global_load_ic.(ci) <-
              (match Property_map.get global_obj.properties pkey with
              | Some (DataProperty _ as entry) ->
                  Some { gl_entry = Some entry; gl_miss = false }
              | _ -> Some { gl_entry = None; gl_miss = true });
            continue ())
    (* ── Dynamic variable access (with/eval) ── *)
    | LoadDynamic | LoadDynamicOrUnresolved ->
        let dst = rd () in
        let _ci = ru () in
        set_reg frame dst Value.Undefined;
        continue ()
    | StoreDynamic ->
        let _src = rd () in
        let _ci = ru () in
        continue ()
    (* ── Arithmetic ── *)
    | Add -> (
        let dst = rd () in
        let left = rd () in
        let right = rd () in
        (* Fast path: Int + Int stays as Int (no float conversion, no alloc) *)
        match (get_reg frame left, get_reg frame right) with
        | Int a, Int b ->
            (match safe_int_add a b with
            | Some sum -> set_reg_int frame dst sum
            | None -> set_reg_float frame dst (Float.of_int a +. Float.of_int b));
            continue ()
        | l, r -> (
            match
              ( get_reg_number_cached frame left,
                get_reg_number_cached frame right )
            with
            | Some ln, Some rn ->
                set_reg_number frame dst (ln +. rn);
                continue ()
            | _ -> (
                match add_values vm.ctx l r with
                | Ok v ->
                    set_reg frame dst v;
                    continue ()
                | Error e ->
                    advance ();
                    raise (Js_throw e))))
    | Sub -> (
        let dst = rd () in
        let left = rd () in
        let right = rd () in
        match (get_reg frame left, get_reg frame right) with
        | Int a, Int b ->
            (match safe_int_sub a b with
            | Some diff -> set_reg_int frame dst diff
            | None -> set_reg_float frame dst (Float.of_int a -. Float.of_int b));
            continue ()
        | l, r -> (
            match
              ( get_reg_number_cached frame left,
                get_reg_number_cached frame right )
            with
            | Some ln, Some rn ->
                set_reg_number frame dst (ln -. rn);
                continue ()
            | _ -> (
                match arith_op vm.ctx (fun a b -> a -. b) l r with
                | Ok v ->
                    set_reg frame dst v;
                    continue ()
                | Error e ->
                    advance ();
                    raise (Js_throw e))))
    | Mul -> (
        let dst = rd () in
        let left = rd () in
        let right = rd () in
        match (get_reg frame left, get_reg frame right) with
        | Int a, Int b ->
            (* Use float multiply for safety (overflow) then convert back *)
            let r = Float.of_int a *. Float.of_int b in
            set_reg_number frame dst r;
            continue ()
        | l, r -> (
            match
              ( get_reg_number_cached frame left,
                get_reg_number_cached frame right )
            with
            | Some ln, Some rn ->
                set_reg_number frame dst (ln *. rn);
                continue ()
            | _ -> (
                match arith_op vm.ctx (fun a b -> a *. b) l r with
                | Ok v ->
                    set_reg frame dst v;
                    continue ()
                | Error e ->
                    advance ();
                    raise (Js_throw e))))
    | Div -> (
        let dst = rd () in
        let left = rd () in
        let right = rd () in
        match (get_reg frame left, get_reg frame right) with
        | Int a, Int b when b <> 0 && Int.rem a b = 0 ->
            (* Integer division with no remainder *)
            set_reg_int frame dst (a / b);
            continue ()
        | l, r -> (
            match
              ( get_reg_number_cached frame left,
                get_reg_number_cached frame right )
            with
            | Some ln, Some rn ->
                set_reg_number frame dst (ln /. rn);
                continue ()
            | _ -> (
                match arith_op vm.ctx (fun a b -> a /. b) l r with
                | Ok v ->
                    set_reg frame dst v;
                    continue ()
                | Error e ->
                    advance ();
                    raise (Js_throw e))))
    | Rem -> (
        let dst = rd () in
        let left = rd () in
        let right = rd () in
        match (get_reg frame left, get_reg frame right) with
        | Int a, Int b when b <> 0 ->
            set_reg_int frame dst (Int.rem a b);
            continue ()
        | l, r -> (
            match
              ( get_reg_number_cached frame left,
                get_reg_number_cached frame right )
            with
            | Some ln, Some rn ->
                set_reg_number frame dst (Float.mod_float ln rn);
                continue ()
            | _ -> (
                match arith_op vm.ctx Float.mod_float l r with
                | Ok v ->
                    set_reg frame dst v;
                    continue ()
                | Error e ->
                    advance ();
                    raise (Js_throw e))))
    | Exp -> (
        let dst = rd () in
        let left = rd () in
        let right = rd () in
        match
          arith_op vm.ctx Float.( ** ) (get_reg frame left)
            (get_reg frame right)
        with
        | Ok v ->
            set_reg frame dst v;
            continue ()
        | Error e ->
            advance ();
            raise (Js_throw e))
    (* ── Bitwise ── *)
    | BitAnd -> (
        let dst = rd () in
        let l = rd () in
        let r = rd () in
        match (get_reg frame l, get_reg frame r) with
        | Int a, Int b ->
            set_reg_int frame dst (a land b);
            continue ()
        | lv, rv -> (
            match bitwise_op vm.ctx (fun a b -> a land b) lv rv with
            | Ok v ->
                set_reg frame dst v;
                continue ()
            | Error e ->
                advance ();
                raise (Js_throw e)))
    | BitOr -> (
        let dst = rd () in
        let l = rd () in
        let r = rd () in
        match (get_reg frame l, get_reg frame r) with
        | Int a, Int b ->
            set_reg_int frame dst (a lor b);
            continue ()
        | lv, rv -> (
            match bitwise_op vm.ctx (fun a b -> a lor b) lv rv with
            | Ok v ->
                set_reg frame dst v;
                continue ()
            | Error e ->
                advance ();
                raise (Js_throw e)))
    | BitXor -> (
        let dst = rd () in
        let l = rd () in
        let r = rd () in
        match (get_reg frame l, get_reg frame r) with
        | Int a, Int b ->
            set_reg_int frame dst (a lxor b);
            continue ()
        | lv, rv -> (
            match bitwise_op vm.ctx (fun a b -> a lxor b) lv rv with
            | Ok v ->
                set_reg frame dst v;
                continue ()
            | Error e ->
                advance ();
                raise (Js_throw e)))
    | ShiftLeft -> (
        let dst = rd () in
        let l = rd () in
        let r = rd () in
        match (get_reg frame l, get_reg frame r) with
        | Int a, Int b ->
            set_reg_int frame dst (a lsl (b land 0x1F));
            continue ()
        | lv, rv -> (
            match bitwise_op vm.ctx (fun a b -> a lsl (b land 0x1F)) lv rv with
            | Ok v ->
                set_reg frame dst v;
                continue ()
            | Error e ->
                advance ();
                raise (Js_throw e)))
    | ShiftRightArithmetic -> (
        let dst = rd () in
        let l = rd () in
        let r = rd () in
        match (get_reg frame l, get_reg frame r) with
        | Int a, Int b ->
            set_reg_int frame dst (a asr (b land 0x1F));
            continue ()
        | lv, rv -> (
            match bitwise_op vm.ctx (fun a b -> a asr (b land 0x1F)) lv rv with
            | Ok v ->
                set_reg frame dst v;
                continue ()
            | Error e ->
                advance ();
                raise (Js_throw e)))
    | ShiftRightLogical -> (
        let dst = rd () in
        let l = rd () in
        let r = rd () in
        match
          (get_reg_number_cached frame l, get_reg_number_cached frame r)
        with
        | Some nl, Some nr ->
            let li = Int32.of_float nl in
            let shift = Int32.to_int_exn (Int32.of_float nr) land 0x1F in
            (* Unsigned right shift: convert to unsigned 32-bit, shift, convert back *)
            let result =
              if Int32.( < ) li 0l then
                let unsigned = Int64.( + ) (Int64.of_int32 li) 0x1_0000_0000L in
                Int64.to_float (Int64.shift_right_logical unsigned shift)
              else Float.of_int (Int32.to_int_exn li asr shift)
            in
            set_reg_number frame dst result;
            continue ()
        | _ -> (
            match
              ( to_number vm.ctx (get_reg frame l),
                to_number vm.ctx (get_reg frame r) )
            with
            | Ok nl, Ok nr ->
                let li = Int32.of_float nl in
                let shift = Int32.to_int_exn (Int32.of_float nr) land 0x1F in
                let result =
                  if Int32.( < ) li 0l then
                    let unsigned =
                      Int64.( + ) (Int64.of_int32 li) 0x1_0000_0000L
                    in
                    Int64.to_float (Int64.shift_right_logical unsigned shift)
                  else Float.of_int (Int32.to_int_exn li asr shift)
                in
                set_reg_number frame dst result;
                continue ()
            | Error e, _ | _, Error e ->
                advance ();
                raise (Js_throw e)))
    (* ── Comparison ── *)
    | LooseEqual -> (
        let dst = rd () in
        let l = rd () in
        let r = rd () in
        match (get_reg frame l, get_reg frame r) with
        | Int a, Int b ->
            set_reg frame dst (if a = b then Value.js_true else Value.js_false);
            continue ()
        | lv, rv ->
            let result = loose_equal vm.ctx lv rv in
            set_reg frame dst (Value.of_bool result);
            continue ())
    | LooseNotEqual -> (
        let dst = rd () in
        let l = rd () in
        let r = rd () in
        match (get_reg frame l, get_reg frame r) with
        | Int a, Int b ->
            set_reg frame dst (if a <> b then Value.js_true else Value.js_false);
            continue ()
        | lv, rv ->
            let result = loose_equal vm.ctx lv rv in
            set_reg frame dst (Value.of_bool (not result));
            continue ())
    | StrictEqual -> (
        let dst = rd () in
        let l = rd () in
        let r = rd () in
        match (get_reg frame l, get_reg frame r) with
        | Int a, Int b ->
            set_reg frame dst (if a = b then Value.js_true else Value.js_false);
            continue ()
        | lv, rv ->
            set_reg frame dst (Value.of_bool (Value.strict_equal lv rv));
            continue ())
    | StrictNotEqual -> (
        let dst = rd () in
        let l = rd () in
        let r = rd () in
        match (get_reg frame l, get_reg frame r) with
        | Int a, Int b ->
            set_reg frame dst (if a <> b then Value.js_true else Value.js_false);
            continue ()
        | lv, rv ->
            set_reg frame dst (Value.of_bool (not (Value.strict_equal lv rv)));
            continue ())
    | LessThan -> (
        let dst = rd () in
        let l = rd () in
        let r = rd () in
        (* Fast path: Int < Int — no allocation *)
        match (get_reg frame l, get_reg frame r) with
        | Int a, Int b ->
            set_reg frame dst (if a < b then Value.js_true else Value.js_false);
            continue ()
        | lv, rv -> (
            match
              (get_reg_number_cached frame l, get_reg_number_cached frame r)
            with
            | Some ln, Some rn ->
                set_reg frame dst
                  (if Float.(ln < rn) then Value.js_true else Value.js_false);
                continue ()
            | _ -> (
                match less_than vm.ctx lv rv with
                | Ok v ->
                    set_reg frame dst v;
                    continue ()
                | Error e ->
                    advance ();
                    raise (Js_throw e))))
    | LessThanOrEqual -> (
        let dst = rd () in
        let l = rd () in
        let r = rd () in
        match (get_reg frame l, get_reg frame r) with
        | Int a, Int b ->
            set_reg frame dst (if a <= b then Value.js_true else Value.js_false);
            continue ()
        | lv, rv -> (
            match
              (get_reg_number_cached frame l, get_reg_number_cached frame r)
            with
            | Some ln, Some rn ->
                set_reg frame dst
                  (if Float.(ln <= rn) then Value.js_true else Value.js_false);
                continue ()
            | _ -> (
                (* x <= y  iff  !(y < x) *)
                match less_than vm.ctx rv lv with
                | Ok (Boolean b) ->
                    set_reg frame dst (Value.Boolean (not b));
                    continue ()
                | Ok _ ->
                    set_reg frame dst (Value.Boolean false);
                    continue ()
                | Error e ->
                    advance ();
                    raise (Js_throw e))))
    | GreaterThan -> (
        let dst = rd () in
        let l = rd () in
        let r = rd () in
        match (get_reg frame l, get_reg frame r) with
        | Int a, Int b ->
            set_reg frame dst (if a > b then Value.js_true else Value.js_false);
            continue ()
        | lv, rv -> (
            match
              (get_reg_number_cached frame l, get_reg_number_cached frame r)
            with
            | Some ln, Some rn ->
                set_reg frame dst
                  (if Float.(ln > rn) then Value.js_true else Value.js_false);
                continue ()
            | _ -> (
                (* x > y  iff  y < x *)
                match less_than vm.ctx rv lv with
                | Ok v ->
                    set_reg frame dst v;
                    continue ()
                | Error e ->
                    advance ();
                    raise (Js_throw e))))
    | GreaterThanOrEqual -> (
        let dst = rd () in
        let l = rd () in
        let r = rd () in
        match (get_reg frame l, get_reg frame r) with
        | Int a, Int b ->
            set_reg frame dst (if a >= b then Value.js_true else Value.js_false);
            continue ()
        | lv, rv -> (
            match
              (get_reg_number_cached frame l, get_reg_number_cached frame r)
            with
            | Some ln, Some rn ->
                set_reg frame dst
                  (if Float.(ln >= rn) then Value.js_true else Value.js_false);
                continue ()
            | _ -> (
                (* x >= y  iff  !(x < y) *)
                match less_than vm.ctx lv rv with
                | Ok (Boolean b) ->
                    set_reg frame dst (Value.Boolean (not b));
                    continue ()
                | Ok _ ->
                    set_reg frame dst (Value.Boolean false);
                    continue ()
                | Error e ->
                    advance ();
                    raise (Js_throw e))))
    (* ── Unary ── *)
    | Neg -> (
        let dst = rd () in
        let src = rd () in
        match get_reg frame src with
        | Int i ->
            (if i = 0 then
               (* -0 must be Float -0.0 per spec *)
               set_reg_float frame dst (-0.0)
             else
               match safe_int_sub 0 i with
               | Some n -> set_reg_int frame dst n
               | None -> set_reg_float frame dst (Float.neg (Float.of_int i)));
            continue ()
        | Float f ->
            set_reg_float frame dst (Float.neg f);
            continue ()
        | v -> (
            match to_number vm.ctx v with
            | Ok n ->
                set_reg_number frame dst (Float.neg n);
                continue ()
            | Error e ->
                advance ();
                raise (Js_throw e)))
    | Inc -> (
        let dst = rd () in
        (* Fast path: Int increment — no allocation, no float conversion *)
        match get_reg frame dst with
        | Int i ->
            (match safe_int_add i 1 with
            | Some n -> set_reg_int frame dst n
            | None -> set_reg_float frame dst (Float.of_int i +. 1.0));
            continue ()
        | Float f ->
            set_reg_number frame dst (f +. 1.0);
            continue ()
        | v -> (
            match to_number vm.ctx v with
            | Ok n ->
                set_reg_number frame dst (n +. 1.0);
                continue ()
            | Error e ->
                advance ();
                raise (Js_throw e)))
    | Dec -> (
        let dst = rd () in
        match get_reg frame dst with
        | Int i ->
            (match safe_int_sub i 1 with
            | Some n -> set_reg_int frame dst n
            | None -> set_reg_float frame dst (Float.of_int i -. 1.0));
            continue ()
        | Float f ->
            set_reg_number frame dst (f -. 1.0);
            continue ()
        | v -> (
            match to_number vm.ctx v with
            | Ok n ->
                set_reg_number frame dst (n -. 1.0);
                continue ()
            | Error e ->
                advance ();
                raise (Js_throw e)))
    | LogNot -> (
        let dst = rd () in
        let src = rd () in
        match get_reg frame src with
        | Boolean b ->
            set_reg frame dst (if b then Value.js_false else Value.js_true);
            continue ()
        | Undefined | Null ->
            set_reg frame dst Value.js_true;
            continue ()
        | Int i ->
            set_reg frame dst (if i = 0 then Value.js_true else Value.js_false);
            continue ()
        | v ->
            set_reg frame dst
              (if to_boolean v then Value.js_false else Value.js_true);
            continue ())
    | BitNot -> (
        let dst = rd () in
        let src = rd () in
        match get_reg frame src with
        | Int i ->
            set_reg_int frame dst (lnot i);
            continue ()
        | v -> (
            match to_number vm.ctx v with
            | Ok n ->
                let i = Int32.to_int_exn (Int32.of_float n) in
                set_reg_number frame dst (Float.of_int (lnot i));
                continue ()
            | Error e ->
                advance ();
                raise (Js_throw e)))
    | TypeOf ->
        let dst = rd () in
        let src = rd () in
        set_reg frame dst
          (Value.String
             (Js_string.of_string (Value.typeof_string (get_reg frame src))));
        continue ()
    | In -> (
        let dst = rd () in
        let key_reg = rd () in
        let obj_reg = rd () in
        match get_reg frame obj_reg with
        | Object obj ->
            let key =
              match get_reg frame key_reg with
              | String s -> Js_string.to_string s
              | Int i -> Int.to_string i
              | _ -> "undefined"
            in
            set_reg frame dst (Value.Boolean (Js_object.has_property obj key));
            continue ()
        | _ ->
            advance ();
            raise
              (Js_throw
                 (type_error vm.ctx "Cannot use 'in' operator on non-object")))
    | InstanceOf ->
        let dst = rd () in
        let l = rd () in
        let r = rd () in
        let lhs = get_reg frame l in
        let rhs = get_reg frame r in
        (* OrdinaryHasInstance — ES2024 7.3.22 *)
        let result =
          match (lhs, rhs) with
          | Object v_obj, Object fn_obj when Value.is_callable rhs -> (
              let f_proto = Js_object.get_property fn_obj "prototype" in
              match f_proto with
              | Object f_proto_obj ->
                  let rec walk (o : Value.obj) =
                    match o.prototype with
                    | Object p ->
                        if phys_equal p f_proto_obj then true else walk p
                    | _ -> false
                  in
                  walk v_obj
              | _ -> false)
          | _ -> false
        in
        set_reg frame dst (Value.Boolean result);
        continue ()
    | ToNumber -> (
        let dst = rd () in
        let src = rd () in
        let v = get_reg frame src in
        (* Fast path: Int and Float are already numbers *)
        match v with
        | Int n ->
            set_reg_int frame dst n;
            continue ()
        | Float f ->
            set_reg_float frame dst f;
            continue ()
        | _ -> (
            match to_number vm.ctx v with
            | Ok n ->
                set_reg_number frame dst n;
                continue ()
            | Error e ->
                advance ();
                raise (Js_throw e)))
    | ToNumeric -> (
        let dst = rd () in
        let src = rd () in
        let v = get_reg frame src in
        match v with
        | Int n ->
            set_reg_int frame dst n;
            continue ()
        | Float f ->
            set_reg_float frame dst f;
            continue ()
        | BigInt _ ->
            set_reg frame dst v;
            continue ()
        | _ -> (
            match to_number vm.ctx v with
            | Ok n ->
                set_reg_number frame dst n;
                continue ()
            | Error e ->
                advance ();
                raise (Js_throw e)))
    | ToString -> (
        let dst = rd () in
        let src = rd () in
        match to_string vm.ctx (get_reg frame src) with
        | Ok s ->
            set_reg frame dst (Value.String s);
            continue ()
        | Error e ->
            advance ();
            raise (Js_throw e))
    | ToPropertyKey -> (
        let dst = rd () in
        let src = rd () in
        match to_string vm.ctx (get_reg frame src) with
        | Ok s ->
            set_reg frame dst (Value.String s);
            continue ()
        | Error e ->
            advance ();
            raise (Js_throw e))
    | ToObject -> (
        let dst = rd () in
        let src = rd () in
        (* Simplified: wrap primitives *)
        match get_reg frame src with
        | Object _ as v ->
            set_reg frame dst v;
            continue ()
        | Undefined | Null ->
            advance ();
            raise
              (Js_throw
                 (type_error vm.ctx "Cannot convert undefined or null to object"))
        | v ->
            let obj = Js_object.create () in
            (* TODO: proper wrapper objects *)
            ignore v;
            set_reg frame dst (Value.Object obj);
            continue ())
    (* ── Jumps ── *)
    | Jump ->
        let offset = read_signed bc pc width in
        frame.pc <- opcode_pc + offset;
        dispatch_inner vm frame
    | JumpConstant -> (
        let ci = ru () in
        match Constant_table.get ct ci with
        | CBytecodeOffset off ->
            frame.pc <- off;
            dispatch_inner vm frame
        | _ -> continue ())
    | JumpTrue ->
        let cond = rd () in
        let offset = read_signed bc pc width in
        if Value.strict_equal (get_reg frame cond) (Value.Boolean true) then (
          frame.pc <- opcode_pc + offset;
          dispatch_inner vm frame)
        else continue ()
    | JumpTrueConstant ->
        let cond = rd () in
        let ci = ru () in
        if Value.strict_equal (get_reg frame cond) (Value.Boolean true) then
          match Constant_table.get ct ci with
          | CBytecodeOffset off ->
              frame.pc <- off;
              dispatch_inner vm frame
          | _ -> continue ()
        else continue ()
    | JumpToBooleanTrue ->
        let cond = rd () in
        let offset = read_signed bc pc width in
        (* Fast paths for common truthy checks *)
        let is_truthy =
          match get_reg frame cond with
          | Boolean b -> b
          | Int i -> i <> 0
          | Undefined | Null -> false
          | v -> to_boolean v
        in
        if is_truthy then (
          frame.pc <- opcode_pc + offset;
          dispatch_inner vm frame)
        else continue ()
    | JumpToBooleanTrueConstant ->
        let cond = rd () in
        let ci = ru () in
        let is_truthy =
          match get_reg frame cond with
          | Boolean b -> b
          | Int i -> i <> 0
          | Undefined | Null -> false
          | v -> to_boolean v
        in
        if is_truthy then
          match Constant_table.get ct ci with
          | CBytecodeOffset off ->
              frame.pc <- off;
              dispatch_inner vm frame
          | _ -> continue ()
        else continue ()
    | JumpToBooleanFalse ->
        let cond = rd () in
        let offset = read_signed bc pc width in
        let is_falsy =
          match get_reg frame cond with
          | Boolean b -> not b
          | Int i -> i = 0
          | Undefined | Null -> true
          | v -> not (to_boolean v)
        in
        if is_falsy then (
          frame.pc <- opcode_pc + offset;
          dispatch_inner vm frame)
        else continue ()
    | JumpToBooleanFalseConstant ->
        let cond = rd () in
        let ci = ru () in
        let is_falsy =
          match get_reg frame cond with
          | Boolean b -> not b
          | Int i -> i = 0
          | Undefined | Null -> true
          | v -> not (to_boolean v)
        in
        if is_falsy then
          match Constant_table.get ct ci with
          | CBytecodeOffset off ->
              frame.pc <- off;
              dispatch_inner vm frame
          | _ -> continue ()
        else continue ()
    | JumpFalse ->
        let cond = rd () in
        let offset = read_signed bc pc width in
        if Value.strict_equal (get_reg frame cond) (Value.Boolean false) then (
          frame.pc <- opcode_pc + offset;
          dispatch_inner vm frame)
        else continue ()
    | JumpFalseConstant ->
        let cond = rd () in
        let ci = ru () in
        if Value.strict_equal (get_reg frame cond) (Value.Boolean false) then
          match Constant_table.get ct ci with
          | CBytecodeOffset off ->
              frame.pc <- off;
              dispatch_inner vm frame
          | _ -> continue ()
        else continue ()
    | JumpNotUndefined ->
        let cond = rd () in
        let offset = read_signed bc pc width in
        if not (Value.is_undefined (get_reg frame cond)) then (
          frame.pc <- opcode_pc + offset;
          dispatch_inner vm frame)
        else continue ()
    | JumpNotUndefinedConstant ->
        let cond = rd () in
        let ci = ru () in
        if not (Value.is_undefined (get_reg frame cond)) then
          match Constant_table.get ct ci with
          | CBytecodeOffset off ->
              frame.pc <- off;
              dispatch_inner vm frame
          | _ -> continue ()
        else continue ()
    | JumpNullish ->
        let cond = rd () in
        let offset = read_signed bc pc width in
        if Value.is_nullish (get_reg frame cond) then (
          frame.pc <- opcode_pc + offset;
          dispatch_inner vm frame)
        else continue ()
    | JumpNullishConstant ->
        let cond = rd () in
        let ci = ru () in
        if Value.is_nullish (get_reg frame cond) then
          match Constant_table.get ct ci with
          | CBytecodeOffset off ->
              frame.pc <- off;
              dispatch_inner vm frame
          | _ -> continue ()
        else continue ()
    | JumpNotNullish ->
        let cond = rd () in
        let offset = read_signed bc pc width in
        if not (Value.is_nullish (get_reg frame cond)) then (
          frame.pc <- opcode_pc + offset;
          dispatch_inner vm frame)
        else continue ()
    | JumpNotNullishConstant ->
        let cond = rd () in
        let ci = ru () in
        if not (Value.is_nullish (get_reg frame cond)) then
          match Constant_table.get ct ci with
          | CBytecodeOffset off ->
              frame.pc <- off;
              dispatch_inner vm frame
          | _ -> continue ()
        else continue ()
    (* ── Return ── *)
    | Ret ->
        let src = rd () in
        RNormal (get_reg frame src)
    (* ── Calls ── *)
    | Call -> (
        let dst = rd () in
        let callee_reg = rd () in
        let argv_reg = rd () in
        let argc = ru () in
        let callee = get_reg frame callee_reg in
        advance ();
        let call_result =
          if argc = 0 then call_value0 vm callee ~this:Value.Undefined
          else if argc = 1 then
            call_value1 vm callee ~this:Value.Undefined
              ~arg1:(get_reg frame argv_reg)
          else
            let args =
              match argc with
              | 2 ->
                  [|
                    get_reg frame argv_reg;
                    get_reg frame (Instruction.consecutive_local argv_reg 1);
                  |]
              | _ -> get_regs frame argv_reg argc
            in
            call_value vm callee ~this:Value.Undefined ~args
        in
        match call_result with
        | RNormal v ->
            set_reg frame dst v;
            dispatch_inner vm frame
        | RThrow e -> raise (Js_throw e))
    | CallWithReceiver -> (
        let dst = rd () in
        let callee_reg = rd () in
        let recv_reg = rd () in
        let argv_reg = rd () in
        let argc = ru () in
        let callee = get_reg frame callee_reg in
        let this = get_reg frame recv_reg in
        advance ();
        let call_result =
          if argc = 0 then call_value0 vm callee ~this
          else if argc = 1 then
            call_value1 vm callee ~this ~arg1:(get_reg frame argv_reg)
          else
            let args =
              match argc with
              | 2 ->
                  [|
                    get_reg frame argv_reg;
                    get_reg frame (Instruction.consecutive_local argv_reg 1);
                  |]
              | _ -> get_regs frame argv_reg argc
            in
            call_value vm callee ~this ~args
        in
        match call_result with
        | RNormal v ->
            set_reg frame dst v;
            dispatch_inner vm frame
        | RThrow e -> raise (Js_throw e))
    | CallVarargs -> (
        let dst = rd () in
        let callee_reg = rd () in
        let _recv_reg = rd () in
        let _args_array_reg = rd () in
        advance ();
        (* Simplified: call with no args *)
        let callee = get_reg frame callee_reg in
        match call_value0 vm callee ~this:Value.Undefined with
        | RNormal v ->
            set_reg frame dst v;
            dispatch_inner vm frame
        | RThrow e -> raise (Js_throw e))
    | CallMaybeEval | CallMaybeEvalVarargs ->
        (* Skip all operands based on operand spec *)
        let specs = Instruction.operands opcode in
        Array.iter specs ~f:(fun spec ->
            match spec with
            | Instruction.ORegister | Instruction.OSInt ->
                ignore (read_signed bc pc width)
            | Instruction.OUInt | Instruction.OConstantIndex ->
                ignore (read_unsigned bc pc width));
        set_reg frame (rd ()) Value.Undefined;
        continue ()
    (* ── Construct ── *)
    | Construct -> (
        let dst = rd () in
        let callee_reg = rd () in
        let _new_target_reg = rd () in
        let argv_reg = rd () in
        let argc = ru () in
        let callee = get_reg frame callee_reg in
        advance ();
        (* ES2024 13.3.6: Construct with proper prototype linking *)
        let proto =
          match callee with
          | Object fn_obj -> (
              let p = Js_object.get_property fn_obj "prototype" in
              match p with
              | Object _ -> p
              | _ -> Value.Object vm.ctx.intrinsics.object_prototype)
          | _ -> Value.Object vm.ctx.intrinsics.object_prototype
        in
        let new_obj = Js_object.create_with_proto proto in
        let call_result =
          if argc = 0 then call_value0 vm callee ~this:(Value.Object new_obj)
          else if argc = 1 then
            call_value1 vm callee ~this:(Value.Object new_obj)
              ~arg1:(get_reg frame argv_reg)
          else
            let args =
              match argc with
              | 2 ->
                  [|
                    get_reg frame argv_reg;
                    get_reg frame (Instruction.consecutive_local argv_reg 1);
                  |]
              | _ -> get_regs frame argv_reg argc
            in
            call_value vm callee ~this:(Value.Object new_obj) ~args
        in
        match call_result with
        | RNormal (Object _ as v) ->
            set_reg frame dst v;
            dispatch_inner vm frame
        | RNormal _ ->
            set_reg frame dst (Value.Object new_obj);
            dispatch_inner vm frame
        | RThrow e -> raise (Js_throw e))
    | ConstructVarargs ->
        let dst = rd () in
        let _callee_reg = rd () in
        let _new_target_reg = rd () in
        let _args_array_reg = rd () in
        advance ();
        set_reg frame dst (Value.Object (Js_object.create ()));
        dispatch_inner vm frame
    | DefaultSuperCall ->
        let specs = Instruction.operands opcode in
        Array.iter specs ~f:(fun spec ->
            match spec with
            | ORegister | OSInt -> ignore (rd ())
            | OUInt | OConstantIndex -> ignore (ru ()));
        continue ()
    (* ── Property access ── *)
    | GetProperty -> (
        (match !active_profile with
        | Some p -> p.property_lookups <- p.property_lookups + 1
        | None -> ());
        let dst = rd () in
        let obj_reg = rd () in
        let key_reg = rd () in
        let ic_slot = opcode_pc in
        let this_val = get_reg frame obj_reg in
        match this_val with
        | Object obj -> (
            let key = get_reg frame key_reg in
            match (frame.dynamic_get_ic.(ic_slot), key) with
            | Some ic, String s
              when phys_equal ic.dg_obj obj
                   && ic.dg_version = obj.property_version
                   &&
                   match ic.dg_key with DKey_string ks -> Js_string.equal ks s
              -> (
                match ic.dg_entry with
                | DataProperty { pe_value; _ } ->
                    set_reg frame dst pe_value;
                    continue ()
                | _ ->
                    frame.dynamic_get_ic.(ic_slot) <- None;
                    set_reg frame dst Value.Undefined;
                    continue ())
            | _ -> (
                match key with
                | Int idx when idx >= 0 -> (
                    frame.dynamic_get_ic.(ic_slot) <- None;
                    match obj.internal with
                    | Array data when idx < data.arr_length -> (
                        match obj.elements with
                        | Dense arr when idx < Array.length arr ->
                            set_reg frame dst arr.(idx);
                            continue ()
                        | _ ->
                            set_reg frame dst (Js_object.get_element obj idx);
                            continue ())
                    | _ -> (
                        let pkey = Property.Key_index idx in
                        match Js_object.walk_proto_chain_entry obj pkey with
                        | Some (DataProperty { pe_value; _ }) ->
                            set_reg frame dst pe_value;
                            continue ()
                        | Some (AccessorProperty { pe_get = Object getter; _ })
                          -> (
                            advance ();
                            match
                              call_value0 vm (Value.Object getter)
                                ~this:this_val
                            with
                            | RNormal v ->
                                set_reg frame dst v;
                                dispatch_inner vm frame
                            | RThrow e -> raise (Js_throw e))
                        | _ ->
                            set_reg frame dst Value.Undefined;
                            continue ()))
                | _ -> (
                    let pkey = key_of_dynamic_value key in
                    (* Special-case "length" for arrays *)
                    match (pkey, obj.internal) with
                    | Property.Key_string "length", Array data ->
                        frame.dynamic_get_ic.(ic_slot) <- None;
                        set_reg_int frame dst data.arr_length;
                        continue ()
                    | _ -> (
                        match Js_object.walk_proto_chain_entry obj pkey with
                        | Some (DataProperty _ as entry) ->
                            let pe_value =
                              match entry with
                              | DataProperty e -> e.pe_value
                              | _ -> assert false
                            in
                            (match key with
                            | String s ->
                                frame.dynamic_get_ic.(ic_slot) <-
                                  Some
                                    {
                                      dg_obj = obj;
                                      dg_version = obj.property_version;
                                      dg_key = DKey_string s;
                                      dg_entry = entry;
                                    }
                            | _ -> frame.dynamic_get_ic.(ic_slot) <- None);
                            set_reg frame dst pe_value;
                            continue ()
                        | Some (AccessorProperty { pe_get = Object getter; _ })
                          -> (
                            frame.dynamic_get_ic.(ic_slot) <- None;
                            advance ();
                            match
                              call_value0 vm (Value.Object getter)
                                ~this:this_val
                            with
                            | RNormal v ->
                                set_reg frame dst v;
                                dispatch_inner vm frame
                            | RThrow e -> raise (Js_throw e))
                        | Some (AccessorProperty _) ->
                            frame.dynamic_get_ic.(ic_slot) <- None;
                            set_reg frame dst Value.Undefined;
                            continue ()
                        | None ->
                            frame.dynamic_get_ic.(ic_slot) <- None;
                            set_reg frame dst Value.Undefined;
                            continue ()))))
        | Null | Undefined ->
            advance ();
            raise
              (Js_throw
                 (type_error vm.ctx "Cannot read properties of null/undefined"))
        | _ ->
            (* Primitives: return undefined for now *)
            set_reg frame dst Value.Undefined;
            continue ())
    | SetProperty -> (
        let obj_reg = rd () in
        let key_reg = rd () in
        let val_reg = rd () in
        let this_val = get_reg frame obj_reg in
        match this_val with
        | Object obj -> (
            let new_val = get_reg frame val_reg in
            match get_reg frame key_reg with
            | Int idx when idx >= 0 ->
                Js_object.set_element obj idx new_val;
                continue ()
            | key_val -> (
                let pkey = key_of_dynamic_value key_val in
                (* Check for accessor setter on prototype chain *)
                match Js_object.walk_proto_chain_entry obj pkey with
                | Some (AccessorProperty { pe_set = Object setter; _ }) -> (
                    advance ();
                    match
                      call_value1 vm (Value.Object setter) ~this:this_val
                        ~arg1:new_val
                    with
                    | RNormal _ -> dispatch_inner vm frame
                    | RThrow e -> raise (Js_throw e))
                | _ ->
                    (* Normal data property set *)
                    Js_object.set_by_key obj pkey new_val;
                    continue ()))
        | _ -> continue ())
    | DefineProperty -> (
        let obj_reg = rd () in
        let key_reg = rd () in
        let val_reg = rd () in
        match get_reg frame obj_reg with
        | Object obj ->
            let key_str =
              match get_reg frame key_reg with
              | String s -> Js_string.to_string s
              | Int i -> Int.to_string i
              | _ -> "undefined"
            in
            Js_object.set_property obj key_str (get_reg frame val_reg);
            continue ()
        | _ -> continue ())
    | GetNamedProperty -> (
        (match !active_profile with
        | Some p -> p.property_lookups <- p.property_lookups + 1
        | None -> ());
        let dst = rd () in
        let obj_reg = rd () in
        let ci = ru () in
        let ic_slot = opcode_pc in
        let this_val = get_reg frame obj_reg in
        let pkey = named_key ci in
        let cache_named_get_ic ~(receiver : Js_object.t) entry =
          frame.named_get_ic.(ic_slot) <-
            Some
              {
                ic_obj = receiver;
                ic_version = receiver.property_version;
                ic_entry = entry;
                ic_proto = None;
                ic_proto_version = 0;
              }
        in
        let cache_named_get_ic_proto ~(receiver : Js_object.t)
            ~(proto : Js_object.t) entry =
          frame.named_get_ic.(ic_slot) <-
            Some
              {
                ic_obj = receiver;
                ic_version = receiver.property_version;
                ic_entry = entry;
                ic_proto = Some proto;
                ic_proto_version = proto.property_version;
              }
        in
        let resolve_named_property (obj : Js_object.t) =
          let resolve_named_property_slow () =
            match Js_object.walk_proto_chain_entry_string obj pkey with
            | Some (DataProperty { pe_value; _ }) ->
                set_reg frame dst pe_value;
                continue ()
            | Some (AccessorProperty { pe_get = Object getter; _ }) -> (
                advance ();
                match call_value0 vm (Value.Object getter) ~this:this_val with
                | RNormal v ->
                    set_reg frame dst v;
                    dispatch_inner vm frame
                | RThrow e -> raise (Js_throw e))
            | Some (AccessorProperty _) ->
                set_reg frame dst Value.Undefined;
                continue ()
            | None ->
                set_reg frame dst Value.Undefined;
                continue ()
          in
          (* Special-case "length" for arrays *)
          match (pkey, obj.internal) with
          | Property.Key_string "length", Array data ->
              set_reg_int frame dst data.arr_length;
              continue ()
          | _ -> (
              match Property_map.get obj.properties pkey with
              | Some (DataProperty _ as entry) ->
                  let pe_value =
                    match entry with
                    | DataProperty e -> e.pe_value
                    | _ -> assert false
                  in
                  cache_named_get_ic ~receiver:obj entry;
                  set_reg frame dst pe_value;
                  continue ()
              | Some (AccessorProperty { pe_get = Object getter; _ }) -> (
                  frame.named_get_ic.(ic_slot) <- None;
                  advance ();
                  match call_value0 vm (Value.Object getter) ~this:this_val with
                  | RNormal v ->
                      set_reg frame dst v;
                      dispatch_inner vm frame
                  | RThrow e -> raise (Js_throw e))
              | Some (AccessorProperty _) ->
                  frame.named_get_ic.(ic_slot) <- None;
                  set_reg frame dst Value.Undefined;
                  continue ()
              | None -> (
                  frame.named_get_ic.(ic_slot) <- None;
                  let regexp_proto = vm.ctx.intrinsics.regexp_prototype in
                  match (obj.internal, pkey, obj.prototype) with
                  | ( RegExp _,
                      Property.Key_string ("test" | "exec"),
                      Object proto )
                    when phys_equal proto regexp_proto -> (
                      match Property_map.get proto.properties pkey with
                      | Some (DataProperty _ as entry) ->
                          let pe_value =
                            match entry with
                            | DataProperty e -> e.pe_value
                            | _ -> assert false
                          in
                          cache_named_get_ic_proto ~receiver:obj ~proto entry;
                          set_reg frame dst pe_value;
                          continue ()
                      | Some (AccessorProperty { pe_get = Object getter; _ })
                        -> (
                          advance ();
                          match
                            call_value0 vm (Value.Object getter) ~this:this_val
                          with
                          | RNormal v ->
                              set_reg frame dst v;
                              dispatch_inner vm frame
                          | RThrow e -> raise (Js_throw e))
                      | Some (AccessorProperty _) ->
                          set_reg frame dst Value.Undefined;
                          continue ()
                      | None ->
                          set_reg frame dst Value.Undefined;
                          continue ())
                  | _ -> resolve_named_property_slow ()))
        in

        match this_val with
        | Object obj -> (
            match frame.named_get_ic.(ic_slot) with
            | Some ic
              when phys_equal ic.ic_obj obj
                   && ic.ic_version = obj.property_version
                   &&
                   match ic.ic_proto with
                   | None -> true
                   | Some proto -> (
                       ic.ic_proto_version = proto.property_version
                       &&
                       match obj.prototype with
                       | Object current_proto -> phys_equal current_proto proto
                       | _ -> false) -> (
                match ic.ic_entry with
                | DataProperty { pe_value; _ } ->
                    set_reg frame dst pe_value;
                    continue ()
                | _ ->
                    frame.named_get_ic.(ic_slot) <- None;
                    resolve_named_property obj)
            | _ -> resolve_named_property obj)
        | String s -> (
            match pkey with
            | Property.Key_string "length" ->
                set_reg_int frame dst (Js_string.length s);
                continue ()
            | _ -> (
                let proto = vm.ctx.intrinsics.string_prototype in
                match frame.named_get_ic.(ic_slot) with
                | Some ic
                  when phys_equal ic.ic_obj proto
                       && ic.ic_version = proto.property_version -> (
                    match ic.ic_entry with
                    | DataProperty { pe_value; _ } ->
                        set_reg frame dst pe_value;
                        continue ()
                    | _ ->
                        frame.named_get_ic.(ic_slot) <- None;
                        resolve_named_property proto)
                | _ -> resolve_named_property proto))
        | Int _ | Float _ -> (
            let proto = vm.ctx.intrinsics.number_prototype in
            match frame.named_get_ic.(ic_slot) with
            | Some ic
              when phys_equal ic.ic_obj proto
                   && ic.ic_version = proto.property_version -> (
                match ic.ic_entry with
                | DataProperty { pe_value; _ } ->
                    set_reg frame dst pe_value;
                    continue ()
                | _ ->
                    frame.named_get_ic.(ic_slot) <- None;
                    resolve_named_property proto)
            | _ -> resolve_named_property proto)
        | Boolean _ -> (
            let proto = vm.ctx.intrinsics.boolean_prototype in
            match frame.named_get_ic.(ic_slot) with
            | Some ic
              when phys_equal ic.ic_obj proto
                   && ic.ic_version = proto.property_version -> (
                match ic.ic_entry with
                | DataProperty { pe_value; _ } ->
                    set_reg frame dst pe_value;
                    continue ()
                | _ ->
                    frame.named_get_ic.(ic_slot) <- None;
                    resolve_named_property proto)
            | _ -> resolve_named_property proto)
        | Null | Undefined ->
            advance ();
            raise
              (Js_throw
                 (type_error vm.ctx
                    (Printf.sprintf
                       "Cannot read properties of %s (reading '%s')"
                       (Value.typeof_string this_val)
                       (Property.key_to_string pkey))))
        | _ ->
            set_reg frame dst Value.Undefined;
            continue ())
    | SetNamedProperty -> (
        let obj_reg = rd () in
        let ci = ru () in
        let val_reg = rd () in
        let ic_slot = opcode_pc in
        let this_val = get_reg frame obj_reg in
        match this_val with
        | Object obj -> (
            let new_val = get_reg frame val_reg in
            let pkey = named_key ci in
            let obj_ver = obj.property_version in
            match frame.named_set_ic.(ic_slot) with
            | Some sic
              when phys_equal sic.sic_obj obj && sic.sic_version = obj_ver ->
                Js_object.set_by_key obj pkey new_val;
                sic.sic_version <- obj.property_version;
                continue ()
            | _ -> (
                (* Check for accessor setter on prototype chain *)
                match Js_object.walk_proto_chain_entry_string obj pkey with
                | Some (AccessorProperty { pe_set = Object setter; _ }) -> (
                    frame.named_set_ic.(ic_slot) <- None;
                    advance ();
                    match
                      call_value vm (Value.Object setter) ~this:this_val
                        ~args:[| new_val |]
                    with
                    | RNormal _ -> dispatch_inner vm frame
                    | RThrow e -> raise (Js_throw e))
                | _ ->
                    Js_object.set_by_key obj pkey new_val;
                    frame.named_set_ic.(ic_slot) <-
                      Some { sic_obj = obj; sic_version = obj.property_version };
                    continue ()))
        | _ -> continue ())
    | DefineNamedProperty -> (
        let obj_reg = rd () in
        let ci = ru () in
        let val_reg = rd () in
        let name =
          match Constant_table.get ct ci with CString s -> s | _ -> ""
        in
        match get_reg frame obj_reg with
        | Object obj ->
            Js_object.set_property obj name (get_reg frame val_reg);
            continue ()
        | _ -> continue ())
    | SetArrayProperty -> (
        let obj_reg = rd () in
        let idx_reg = rd () in
        let val_reg = rd () in
        match get_reg frame obj_reg with
        | Object obj ->
            let idx =
              match get_reg frame idx_reg with
              | Int i -> i
              | Float f -> Float.to_int f
              | _ -> 0
            in
            Js_object.set_element obj idx (get_reg frame val_reg);
            continue ()
        | _ -> continue ())
    | GetSuperProperty | GetNamedSuperProperty | SetSuperProperty ->
        let specs = Instruction.operands opcode in
        Array.iter specs ~f:(fun spec ->
            match spec with
            | ORegister | OSInt -> ignore (rd ())
            | OUInt | OConstantIndex -> ignore (ru ()));
        continue ()
    | DeleteProperty -> (
        let dst = rd () in
        let obj_reg = rd () in
        let key_reg = rd () in
        match get_reg frame obj_reg with
        | Object obj ->
            let key_str =
              match get_reg frame key_reg with
              | String s -> Js_string.to_string s
              | Int i -> Int.to_string i
              | _ -> "undefined"
            in
            let result = Js_object.delete_property obj key_str in
            set_reg frame dst (Value.Boolean result);
            continue ()
        | _ ->
            set_reg frame dst (Value.Boolean true);
            continue ())
    | DeleteBinding ->
        let dst = rd () in
        let _ci = ru () in
        set_reg frame dst (Value.Boolean false);
        continue ()
    | GetPrivateProperty | SetPrivateProperty | DefinePrivateProperty ->
        let specs = Instruction.operands opcode in
        Array.iter specs ~f:(fun spec ->
            match spec with
            | ORegister | OSInt -> ignore (rd ())
            | OUInt | OConstantIndex -> ignore (ru ()));
        continue ()
    | SetPrototypeOf -> (
        let obj_reg = rd () in
        let proto_reg = rd () in
        match get_reg frame obj_reg with
        | Object obj ->
            Js_object.set_prototype obj (get_reg frame proto_reg);
            continue ()
        | _ -> continue ())
    | CopyDataProperties ->
        let specs = Instruction.operands opcode in
        Array.iter specs ~f:(fun spec ->
            match spec with
            | ORegister | OSInt -> ignore (rd ())
            | OUInt | OConstantIndex -> ignore (ru ()));
        continue ()
    | GetMethod ->
        let specs = Instruction.operands opcode in
        Array.iter specs ~f:(fun spec ->
            match spec with
            | ORegister | OSInt -> ignore (rd ())
            | OUInt | OConstantIndex -> ignore (ru ()));
        continue ()
    (* ── Object/Array creation ── *)
    | NewObject ->
        let dst = rd () in
        let obj =
          Js_object.create_with_proto
            (Value.Object vm.ctx.intrinsics.object_prototype)
        in
        set_reg frame dst (Value.Object obj);
        continue ()
    | NewArray ->
        let dst = rd () in
        let obj = Js_object.create_array [||] in
        obj.prototype <- Value.Object vm.ctx.intrinsics.array_prototype;
        set_reg frame dst (Value.Object obj);
        continue ()
    | NewRegExp ->
        let dst = rd () in
        let ci = ru () in
        let pattern, flags =
          match Constant_table.get ct ci with
          | CRegex { pattern; flags } -> (pattern, flags)
          | _ -> ("", "")
        in
        let obj =
          Js_object.create_with_proto
            (Value.Object vm.ctx.intrinsics.regexp_prototype)
        in
        let rd : Value.regexp_data =
          {
            rx_source = pattern;
            rx_flags = flags;
            rx_compiled = None;
            rx_last_input = None;
            rx_last_input_cps = None;
            rx_last_input2 = None;
            rx_last_input_cps2 = None;
            rx_last_global_match_input = None;
            rx_last_global_match_values = None;
            rx_last_global_match_input2 = None;
            rx_last_global_match_values2 = None;
            rx_last_test_input = None;
            rx_last_test_result = None;
            rx_last_test_input2 = None;
            rx_last_test_result2 = None;
            rx_test_cache = [];
          }
        in
        obj.internal <- RegExp rd;
        Js_object.set_property_with_flags obj "source"
          (Value.String (Js_string.of_string pattern))
          (Property.make_flags ~writable:false ~enumerable:false
             ~configurable:true);
        Js_object.set_property_with_flags obj "flags"
          (Value.String (Js_string.of_string flags))
          (Property.make_flags ~writable:false ~enumerable:false
             ~configurable:true);
        Js_object.set_property_with_flags obj "global"
          (Value.Boolean (String.contains flags 'g'))
          (Property.make_flags ~writable:false ~enumerable:false
             ~configurable:true);
        Js_object.set_property_with_flags obj "ignoreCase"
          (Value.Boolean (String.contains flags 'i'))
          (Property.make_flags ~writable:false ~enumerable:false
             ~configurable:true);
        Js_object.set_property_with_flags obj "multiline"
          (Value.Boolean (String.contains flags 'm'))
          (Property.make_flags ~writable:false ~enumerable:false
             ~configurable:true);
        Js_object.set_property_with_flags obj "dotAll"
          (Value.Boolean (String.contains flags 's'))
          (Property.make_flags ~writable:false ~enumerable:false
             ~configurable:true);
        Js_object.set_property_with_flags obj "unicode"
          (Value.Boolean (String.contains flags 'u'))
          (Property.make_flags ~writable:false ~enumerable:false
             ~configurable:true);
        Js_object.set_property_with_flags obj "sticky"
          (Value.Boolean (String.contains flags 'y'))
          (Property.make_flags ~writable:false ~enumerable:false
             ~configurable:true);
        Js_object.set_property_with_flags obj "lastIndex" (Value.int 0)
          (Property.make_flags ~writable:true ~enumerable:false
             ~configurable:false);
        set_reg frame dst (Value.Object obj);
        continue ()
    (* ── Closures ── *)
    | NewClosure -> (
        let dst = rd () in
        let ci = ru () in
        match Constant_table.get ct ci with
        | CFunction func_idx ->
            let child_func = vm.program.functions.(func_idx) in
            let closure_scope = frame.scope in
            let closure =
              Js_object.create_function ?name:child_func.name
                ~length:child_func.function_length
                ~is_strict:child_func.is_strict
                ~is_constructor:child_func.is_constructor
                ~fast0:(fun this ->
                  match
                    execute_function vm child_func ~this ~args:[||]
                      ~scope:closure_scope
                  with
                  | RNormal v -> v
                  | RThrow e -> raise (Js_throw e))
                ~fast1:(fun this arg1 ->
                  match
                    execute_function1 vm child_func ~this ~arg1
                      ~scope:closure_scope
                  with
                  | RNormal v -> v
                  | RThrow e -> raise (Js_throw e))
                ~with_metadata_props:false
                (fun this args ->
                  match
                    execute_function vm child_func ~this ~args
                      ~scope:closure_scope
                  with
                  | RNormal v -> v
                  | RThrow e -> raise (Js_throw e))
            in
            (* Link to Function.prototype *)
            closure.prototype <-
              Value.Object vm.ctx.intrinsics.function_prototype;
            (* If constructor, create and link .prototype property *)
            if child_func.is_constructor then (
              let fn_proto =
                Js_object.create_with_proto
                  (Value.Object vm.ctx.intrinsics.object_prototype)
              in
              Js_object.set_property_with_flags fn_proto "constructor"
                (Value.Object closure)
                (Property.make_flags ~writable:true ~enumerable:false
                   ~configurable:true);
              Js_object.set_property_with_flags closure "prototype"
                (Value.Object fn_proto)
                (Property.make_flags ~writable:true ~enumerable:false
                   ~configurable:false));
            set_reg frame dst (Value.Object closure);
            continue ()
        | _ ->
            set_reg frame dst Value.Undefined;
            continue ())
    | NewAsyncClosure | NewGenerator | NewAsyncGenerator ->
        let dst = rd () in
        let _ci = ru () in
        set_reg frame dst Value.Undefined;
        continue ()
    (* ── Scope operations ── *)
    | PushLexicalScope ->
        let ci = ru () in
        let num_slots =
          match Constant_table.get ct ci with
          | CScopeNames names -> Array.length names
          | _ -> 0
        in
        let new_scope =
          Environment.create_declarative_with_slots num_slots frame.scope
        in
        frame.scope <- Some new_scope;
        continue ()
    | PushFunctionScope ->
        let ci = ru () in
        let num_slots =
          match Constant_table.get ct ci with
          | CScopeNames names -> Array.length names
          | _ -> 0
        in
        let new_scope =
          Environment.create_function_env_with_slots ~this:frame.this_value
            num_slots frame.scope
        in
        frame.scope <- Some new_scope;
        continue ()
    | PushWithScope ->
        let _obj_reg = rd () in
        continue ()
    | PopScope -> (
        match frame.scope with
        | Some env ->
            frame.scope <- Environment.outer env;
            continue ()
        | None -> continue ())
    | DupScope ->
        (* For for-loop iteration variable semantics *)
        continue ()
    | LoadFromScope ->
        let dst = rd () in
        let index = ru () in
        let depth = ru () in
        let v =
          if depth = 0 then load_scope_depth0 frame.scope index
          else load_from_scope frame.scope index depth
        in
        set_reg frame dst v;
        continue ()
    | StoreToScope ->
        let src = rd () in
        let index = ru () in
        let depth = ru () in
        store_to_scope frame.scope index depth (get_reg frame src);
        continue ()
    | LoadFromModule ->
        let dst = rd () in
        let index = ru () in
        let depth = ru () in
        let v = load_from_module_scope frame.scope index depth in
        set_reg frame dst v;
        continue ()
    | StoreToModule ->
        let src = rd () in
        let index = ru () in
        let depth = ru () in
        store_to_module_scope frame.scope index depth (get_reg frame src);
        continue ()
    (* ── Exceptions ── *)
    | Throw ->
        let src = rd () in
        advance ();
        raise (Js_throw (get_reg frame src))
    (* ── Misc checks ── *)
    | CheckTdz -> (
        let reg = rd () in
        let ci = ru () in
        let name =
          match Constant_table.get ct ci with
          | CString s -> s
          | _ -> "<unknown>"
        in
        match get_reg frame reg with
        | Undefined ->
            (* TDZ: the binding was never initialized *)
            advance ();
            raise
              (Js_throw
                 (reference_error vm.ctx
                    (Printf.sprintf "Cannot access '%s' before initialization"
                       name)))
        | _ -> continue ())
    | CheckThisInitialized | CheckSuperAlreadyCalled | CheckIteratorResultObject
      ->
        let _reg = rd () in
        continue ()
    | ErrorConst ->
        let _ci = ru () in
        advance ();
        raise (Js_throw (type_error vm.ctx "ErrorConst"))
    | ErrorDeleteSuperProperty ->
        advance ();
        raise (Js_throw (reference_error vm.ctx "Cannot delete super property"))
    | ErrorIteratorNoThrowMethod ->
        advance ();
        raise (Js_throw (type_error vm.ctx "Iterator has no throw method"))
    | RestParameter ->
        let dst = rd () in
        let arr = Js_object.create_array [||] in
        arr.prototype <- Value.Object vm.ctx.intrinsics.array_prototype;
        set_reg frame dst (Value.Object arr);
        continue ()
    | GetSuperConstructor ->
        let dst = rd () in
        set_reg frame dst Value.Undefined;
        continue ()
    (* ── Arguments objects ── *)
    | NewMappedArguments | NewUnmappedArguments ->
        let dst = rd () in
        (* Create an arguments array-like object from the current frame's args *)
        let arg_base =
          Array.length frame.registers - frame.func.num_parameters
        in
        let n = frame.func.num_parameters in
        let args = Array.init n ~f:(fun i -> frame.registers.(arg_base + i)) in
        let obj = Js_object.create_array args in
        obj.prototype <- Value.Object vm.ctx.intrinsics.array_prototype;
        set_reg frame dst (Value.Object obj);
        continue ()
    (* ── Classes ── *)
    | NewClass | NewAccessor | NewPrivateSymbol ->
        let specs = Instruction.operands opcode in
        Array.iter specs ~f:(fun spec ->
            match spec with
            | ORegister | OSInt -> ignore (rd ())
            | OUInt | OConstantIndex -> ignore (ru ()));
        continue ()
    (* ── Iterators ── *)
    | NewForInIterator -> (
        let dst = rd () in
        let obj_reg = rd () in
        match get_reg frame obj_reg with
        | Object obj ->
            let keys = Js_object.own_string_keys obj in
            let iter_obj = Js_object.create () in
            let iter_data : Value.for_in_iterator_data =
              {
                fi_object = obj;
                fi_visited_keys = [];
                fi_remaining_keys = keys;
              }
            in
            iter_obj.internal <- ForInIterator iter_data;
            set_reg frame dst (Value.Object iter_obj);
            continue ()
        | _ ->
            set_reg frame dst Value.Undefined;
            continue ())
    | ForInNext -> (
        let dst = rd () in
        let iter_reg = rd () in
        match get_reg frame iter_reg with
        | Object iter_obj -> (
            match iter_obj.internal with
            | ForInIterator data -> (
                match data.fi_remaining_keys with
                | [] ->
                    set_reg frame dst Value.Undefined;
                    continue ()
                | key :: rest ->
                    data.fi_remaining_keys <- rest;
                    data.fi_visited_keys <- key :: data.fi_visited_keys;
                    set_reg frame dst (Value.String (Js_string.of_string key));
                    continue ())
            | _ ->
                set_reg frame dst Value.Undefined;
                continue ())
        | _ ->
            set_reg frame dst Value.Undefined;
            continue ())
    | GetIterator | GetAsyncIterator | IteratorNext | IteratorUnpackResult
    | IteratorClose | AsyncIteratorCloseStart | AsyncIteratorCloseFinish ->
        let specs = Instruction.operands opcode in
        Array.iter specs ~f:(fun spec ->
            match spec with
            | ORegister | OSInt -> ignore (rd ())
            | OUInt | OConstantIndex -> ignore (ru ()));
        continue ()
    (* ── Generators/Promises/Async ── *)
    | GeneratorStart | Yield | NewPromise | Await | ResolvePromise
    | RejectPromise ->
        let specs = Instruction.operands opcode in
        Array.iter specs ~f:(fun spec ->
            match spec with
            | ORegister | OSInt -> ignore (rd ())
            | OUInt | OConstantIndex -> ignore (ru ()));
        continue ()
    | ImportMeta ->
        let dst = rd () in
        (* Walk scope chain to find the enclosing module env and return its
           cached import.meta (creating it on first access). *)
        let meta =
          let rec find_module_env env =
            match env with
            | Some (Value.Env_module me) -> (
                match me.me_import_meta with
                | Some obj -> obj
                | None ->
                    (* Create import.meta with url, dirname, filename *)
                    let obj = Js_object.create () in
                    let spec = me.me_specifier in
                    Js_object.set_property obj "url"
                      (Value.String (Js_string.of_string ("file://" ^ spec)));
                    Js_object.set_property obj "dirname"
                      (Value.String
                         (Js_string.of_string (Stdlib.Filename.dirname spec)));
                    Js_object.set_property obj "filename"
                      (Value.String (Js_string.of_string spec));
                    me.me_import_meta <- Some obj;
                    obj)
            | Some e -> find_module_env (Environment.outer e)
            | None ->
                (* Fallback: create empty meta if no module env found *)
                Js_object.create ()
          in
          find_module_env frame.scope
        in
        set_reg frame dst (Value.Object meta);
        continue ()
    | DynamicImport -> (
        let dst = rd () in
        let _recv = rd () in
        let src = rd () in
        let specifier_str = Value.to_string (get_reg frame src) in
        (* Find the referrer (current module specifier) from scope chain *)
        let referrer =
          let rec find env =
            match env with
            | Some (Value.Env_module me) -> me.me_specifier
            | Some e -> find (Environment.outer e)
            | None -> "<unknown>"
          in
          find frame.scope
        in
        match vm.ctx.dynamic_import_handler with
        | Some handler -> (
            match handler vm.ctx ~referrer ~specifier:specifier_str with
            | Ok ns_val ->
                set_reg frame dst ns_val;
                continue ()
            | Error exn_val ->
                advance ();
                raise (Js_throw exn_val))
        | None ->
            advance ();
            raise
              (Js_throw (type_error vm.ctx "dynamic import() is not available"))
        )
    (* ── Width prefix (should never reach here) ── *)
    | WidePrefix | ExtraWidePrefix ->
        failwith "VM: unexpected width prefix in dispatch")

(** Call a JS value as a function. *)
and call_value vm callee ~this ~args =
  bump_function_calls ();
  match (callee : Value.t) with
  | Object obj -> (
      match obj.internal with
      | Function { fn_native = Some { nf_callback; _ }; _ } -> (
          (* Native function — catch builtin Js_throw and convert to RThrow *)
          try
            let result = nf_callback this args in
            RNormal result
          with Engine_builtins.Js_throw.Js_throw exn_val -> RThrow exn_val)
      | Function _ ->
          (* JS closure: this shouldn't happen for closures created by NewClosure,
             since those wrap the call in the native callback. But handle it. *)
          RNormal Value.Undefined
      | BoundFunction { bd_target; bd_this; bd_args } ->
          (* Bound function: prepend bound args, use bound this *)
          let combined_args = prepend_args_opt bd_args args in
          call_value vm (Value.Object bd_target) ~this:bd_this
            ~args:combined_args
      | _ ->
          RThrow
            (type_error vm.ctx
               (Printf.sprintf "%s is not a function"
                  (Value.typeof_string callee))))
  | _ ->
      RThrow
        (type_error vm.ctx
           (Printf.sprintf "%s is not a function" (Value.typeof_string callee)))

and call_value0 vm callee ~this =
  bump_function_calls ();
  match (callee : Value.t) with
  | Object obj -> (
      match obj.internal with
      | Function { fn_native = Some { nf_callback; nf_fast0; _ }; _ } -> (
          try
            let result =
              match nf_fast0 with
              | Some fast0 -> fast0 this
              | None -> nf_callback this [||]
            in
            RNormal result
          with Engine_builtins.Js_throw.Js_throw exn_val -> RThrow exn_val)
      | Function _ -> RNormal Value.Undefined
      | BoundFunction { bd_target; bd_this; bd_args } ->
          if Array.length bd_args = 0 then
            call_value0 vm (Value.Object bd_target) ~this:bd_this
          else
            call_value vm (Value.Object bd_target) ~this:bd_this ~args:bd_args
      | _ ->
          RThrow
            (type_error vm.ctx
               (Printf.sprintf "%s is not a function"
                  (Value.typeof_string callee))))
  | _ ->
      RThrow
        (type_error vm.ctx
           (Printf.sprintf "%s is not a function" (Value.typeof_string callee)))

and call_value1 vm callee ~this ~(arg1 : Value.t) =
  bump_function_calls ();
  match (callee : Value.t) with
  | Object obj -> (
      match obj.internal with
      | Function { fn_native = Some { nf_callback; nf_fast1; _ }; _ } -> (
          try
            let result =
              match nf_fast1 with
              | Some fast1 -> fast1 this arg1
              | None -> nf_callback this [| arg1 |]
            in
            RNormal result
          with Engine_builtins.Js_throw.Js_throw exn_val -> RThrow exn_val)
      | Function _ -> RNormal Value.Undefined
      | BoundFunction { bd_target; bd_this; bd_args } ->
          if Array.length bd_args = 0 then
            call_value1 vm (Value.Object bd_target) ~this:bd_this ~arg1
          else
            let combined_args = prepend_args_opt bd_args [| arg1 |] in
            call_value vm (Value.Object bd_target) ~this:bd_this
              ~args:combined_args
      | _ ->
          RThrow
            (type_error vm.ctx
               (Printf.sprintf "%s is not a function"
                  (Value.typeof_string callee))))
  | _ ->
      RThrow
        (type_error vm.ctx
           (Printf.sprintf "%s is not a function" (Value.typeof_string callee)))

(** Execute a bytecode function with the given this/args/scope. *)
and execute_function vm (func : Bytecode_function.t) ~this ~args ~scope =
  if vm.call_depth >= max_call_depth then
    RThrow (range_error vm.ctx "Maximum call stack size exceeded")
  else (
    vm.call_depth <- vm.call_depth + 1;
    let frame = create_frame func ~this ~scope ~args in
    match dispatch vm frame with
    | result ->
        release_frame frame;
        vm.call_depth <- vm.call_depth - 1;
        result
    | exception exn ->
        release_frame frame;
        vm.call_depth <- vm.call_depth - 1;
        raise exn)

and execute_function1 vm (func : Bytecode_function.t) ~this ~arg1 ~scope =
  if vm.call_depth >= max_call_depth then
    RThrow (range_error vm.ctx "Maximum call stack size exceeded")
  else (
    vm.call_depth <- vm.call_depth + 1;
    let frame = create_frame1 func ~this ~scope ~arg1 in
    match dispatch vm frame with
    | result ->
        release_frame frame;
        vm.call_depth <- vm.call_depth - 1;
        result
    | exception exn ->
        release_frame frame;
        vm.call_depth <- vm.call_depth - 1;
        raise exn)

(** Abstract Equality Comparison — ES2024 §7.2.15. *)
and loose_equal ctx (x : Value.t) (y : Value.t) =
  (* Same type: use strict equality *)
  match (x, y) with
  | Undefined, Undefined | Null, Null -> true
  | Undefined, Null | Null, Undefined -> true
  | Int _, Int _ | Float _, Float _ | Int _, Float _ | Float _, Int _ ->
      Value.strict_equal x y
  | Boolean _, Boolean _ -> Value.strict_equal x y
  | String _, String _ -> Value.strict_equal x y
  | Symbol _, Symbol _ -> Value.strict_equal x y
  | Object _, Object _ -> Value.strict_equal x y
  (* Number == String: ToNumber(string) == number *)
  | (Int _ | Float _), String s -> (
      match to_number ctx (Value.String s) with
      | Ok n -> Value.strict_equal x (Value.number n)
      | Error _ -> false)
  | String s, (Int _ | Float _) -> (
      match to_number ctx (Value.String s) with
      | Ok n -> Value.strict_equal (Value.number n) y
      | Error _ -> false)
  (* Boolean == anything: ToNumber(boolean) == anything *)
  | Boolean b, _ -> loose_equal ctx (Value.number (if b then 1.0 else 0.0)) y
  | _, Boolean b -> loose_equal ctx x (Value.number (if b then 1.0 else 0.0))
  | _ -> false

(** Get the slots array from an environment. *)
and get_slots (env : Value.environment) : Value.t array =
  match env with
  | Env_declarative de -> de.de_slots
  | Env_function fe -> fe.fe_declarative.de_slots
  | Env_global ge -> ge.ge_declarative_record.de_slots
  | Env_object _ -> [||]
  | Env_module me -> me.me_declarative.de_slots

(** Get the outer environment from an environment. *)
and get_outer (env : Value.environment) : Value.environment option =
  match env with
  | Env_declarative de -> de.de_outer
  | Env_function fe -> fe.fe_declarative.de_outer
  | Env_global _ -> None
  | Env_object oe -> oe.oe_outer
  | Env_module me -> me.me_declarative.de_outer

(** Load from scope chain at given index and depth. Optimized: depth=0 fast path
    avoids scope chain walk. No tuple allocation. *)
and load_from_scope scope index depth =
  match scope with
  | None -> Value.Undefined
  | Some e ->
      if depth = 0 then
        (* Fast path: direct access at current scope *)
        let slots = get_slots e in
        if index < Array.length slots then slots.(index) else Value.Undefined
      else
        let rec walk env d =
          match env with
          | None -> Value.Undefined
          | Some e ->
              if d = 0 then
                let slots = get_slots e in
                if index < Array.length slots then slots.(index)
                else Value.Undefined
              else walk (get_outer e) (d - 1)
        in
        walk (get_outer e) (depth - 1)

(** Store to scope chain at given index and depth. Optimized: depth=0 fast path
    avoids scope chain walk. No tuple allocation. *)
and store_to_scope scope index depth value =
  match scope with
  | None -> ()
  | Some e ->
      if depth = 0 then
        let slots = get_slots e in
        if index < Array.length slots then slots.(index) <- value
        else
          let rec walk env d =
            match env with
            | None -> ()
            | Some e ->
                if d = 0 then (
                  let slots = get_slots e in
                  if index < Array.length slots then slots.(index) <- value)
                else walk (get_outer e) (d - 1)
          in
          walk (get_outer e) (depth - 1)

(** Get module cells from a scope entry. *)
and get_module_cells (e : Value.environment) : Value.t ref array =
  match e with Env_module me -> me.me_module_cells | _ -> [||]

(** Load from module scope chain using shared mutable cells. *)
and load_from_module_scope scope index depth =
  match scope with
  | None -> Value.Undefined
  | Some e ->
      if depth = 0 then
        let cells = get_module_cells e in
        if index < Array.length cells then !(cells.(index)) else Value.Undefined
      else
        let rec walk env d =
          match env with
          | None -> Value.Undefined
          | Some e ->
              if d = 0 then
                let cells = get_module_cells e in
                if index < Array.length cells then !(cells.(index))
                else Value.Undefined
              else walk (get_outer e) (d - 1)
        in
        walk (get_outer e) (depth - 1)

(** Store to module scope chain using shared mutable cells. *)
and store_to_module_scope scope index depth value =
  match scope with
  | None -> ()
  | Some e ->
      if depth = 0 then
        let cells = get_module_cells e in
        if index < Array.length cells then cells.(index) := value
        else
          let rec walk env d =
            match env with
            | None -> ()
            | Some e ->
                if d = 0 then (
                  let cells = get_module_cells e in
                  if index < Array.length cells then cells.(index) := value)
                else walk (get_outer e) (d - 1)
          in
          walk (get_outer e) (depth - 1)

(* ══════════════════════════════════════════════════════════════════════════
   {1 Public API}
   ══════════════════════════════════════════════════════════════════════════ *)

let execute_program ctx program =
  let vm = { ctx; program; call_depth = 0 } in
  let script = program.script_function in
  let frame =
    create_frame script ~this:Value.Undefined ~scope:(Some ctx.global_env)
      ~args:[||]
  in
  match dispatch vm frame with RNormal v -> Ok v | RThrow e -> Error e

let execute_module_function ctx (program : Bytecode_function.program) ~scope =
  let vm = { ctx; program; call_depth = 0 } in
  let script = program.script_function in
  let frame =
    create_frame script ~this:Value.Undefined ~scope:(Some scope) ~args:[||]
  in
  match dispatch vm frame with RNormal v -> Ok v | RThrow e -> Error e

let eval_source ctx source =
  match Engine_parser.Parse.parse_string source with
  | Error errs ->
      let msgs =
        List.map errs ~f:(fun (e : Engine_parser.Flow_bridge.parse_error) ->
            Printf.sprintf "%d:%d: %s" e.loc.start.line e.loc.start.column
              e.message)
      in
      Error (String.concat ~sep:"\n" msgs)
  | Ok ast -> (
      let analysis = Engine_analyzer.Analyze.analyze ast in
      let program = Engine_bytecode.Generator.compile_program ast analysis in
      match execute_program ctx program with
      | Ok v -> Ok v
      | Error exn_val ->
          let msg =
            match exn_val with
            | Value.Object obj ->
                let name = Js_object.get_property obj "name" in
                let message = Js_object.get_property obj "message" in
                Printf.sprintf "%s: %s"
                  (match name with
                  | String s -> Js_string.to_string s
                  | _ -> "Error")
                  (match message with
                  | String s -> Js_string.to_string s
                  | _ -> "")
            | String s -> Js_string.to_string s
            | _ -> "Unknown error"
          in
          Error msg)
