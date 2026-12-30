(** JavaScript Object operations — ES2024 10.1 *)

type t = Value.obj

(* Dense-to-sparse threshold: if an index exceeds length + this value,
   switch to sparse storage. *)
let sparse_threshold = 1024

(* Global counter for object hash codes *)
let next_hash = ref 1

let[@inline] bump_property_version (obj : t) =
  obj.property_version <- obj.property_version + 1

let[@inline] invalidate_regexp_caches_on_write (obj : t) (key : string) =
  if String.equal key "lastIndex" then
    match obj.internal with
    | RegExp rd ->
        rd.rx_last_global_match_input <- None;
        rd.rx_last_global_match_values <- None;
        rd.rx_last_global_match_input2 <- None;
        rd.rx_last_global_match_values2 <- None;
        rd.rx_last_test_input <- None;
        rd.rx_last_test_result <- None;
        rd.rx_last_test_input2 <- None;
        rd.rx_last_test_result2 <- None;
        rd.rx_test_cache <- []
    | _ -> ()

(* ================================================================== *)
(* Creation                                                            *)
(* ================================================================== *)

let create () : t =
  {
    prototype = Value.Null;
    properties = Property_map.create ();
    elements = Dense [||];
    extensible = true;
    internal = Ordinary;
    property_version = 0;
    hash_code = 0;
  }

let create_with_proto proto : t =
  {
    prototype = proto;
    properties = Property_map.create ();
    elements = Dense [||];
    extensible = true;
    internal = Ordinary;
    property_version = 0;
    hash_code = 0;
  }

let create_array (elts : Value.t array) : t =
  {
    prototype = Value.Null;
    (* Will be set to Array.prototype by runtime *)
    properties = Property_map.create ();
    elements = Dense (Array.copy elts);
    extensible = true;
    internal = Array { arr_length = Array.length elts };
    property_version = 0;
    hash_code = 0;
  }

let create_function ?(name = "") ?(length = 0) ?(is_constructor = true)
    ?(is_strict = false) ?(is_generator = false) ?(is_async = false) ?fast0
    ?fast1 ?home_object ?(with_metadata_props = true) callback : t =
  let fn_data : Value.function_data =
    {
      fn_name = Js_string.of_string name;
      fn_length = length;
      fn_native =
        Some
          {
            nf_callback = callback;
            nf_fast0 = fast0;
            nf_fast1 = fast1;
            nf_name = name;
          };
      fn_environment = None;
      fn_is_constructor = is_constructor;
      fn_is_strict = is_strict;
      fn_is_generator = is_generator;
      fn_is_async = is_async;
      fn_home_object = home_object;
    }
  in
  let props = Property_map.create () in
  if with_metadata_props then (
    (* ES2024 20.2.3: Function objects have non-enumerable "length" and "name" *)
    let non_enum_non_writable =
      Property.make_flags ~writable:false ~enumerable:false ~configurable:true
    in
    Property_map.set props (Property.Key_string "length")
      (Value.DataProperty
         {
           pe_value = Value.number (Float.of_int length);
           pe_flags = non_enum_non_writable;
         });
    Property_map.set props (Property.Key_string "name")
      (Value.DataProperty
         {
           pe_value = Value.String (Js_string.of_string name);
           pe_flags = non_enum_non_writable;
         }));
  {
    prototype = Value.Null;
    (* Will be set to Function.prototype *)
    properties = props;
    elements = Dense [||];
    extensible = true;
    internal = Function fn_data;
    property_version = 0;
    hash_code = 0;
  }

(* ================================================================== *)
(* Own property lookup helpers                                         *)
(* ================================================================== *)

(** Get the raw property entry for an own property (not walking proto chain). *)
let get_own_entry (obj : t) key : Value.property_entry option =
  match key with
  | Property.Key_index idx -> (
      match obj.elements with
      | Dense arr ->
          if idx >= 0 && idx < Array.length arr then
            Some
              (DataProperty
                 { pe_value = arr.(idx); pe_flags = Property.default_flags })
          else None
      | Sparse tbl -> (
          match Hashtbl.find_opt tbl idx with
          | Some v ->
              Some
                (DataProperty
                   { pe_value = v; pe_flags = Property.default_flags })
          | None -> None))
  | _ -> Property_map.get obj.properties key

(** Get the value of an own data property (ignoring accessors). *)
let get_own_value (obj : t) key : Value.t option =
  match get_own_entry obj key with
  | Some (DataProperty entry) -> Some entry.pe_value
  | Some (AccessorProperty _) -> None
  | None -> None

(* ================================================================== *)
(* Prototype chain walk                                                *)
(* ================================================================== *)

(** Walk the prototype chain looking for a property entry. *)
let rec walk_proto_chain_entry (obj : t) key =
  match get_own_entry obj key with
  | Some _ as r -> r
  | None -> (
      match obj.prototype with
      | Value.Object proto -> walk_proto_chain_entry proto key
      | _ -> None)

(** Walk the prototype chain and extract the value (data properties only). *)
let walk_proto_chain (obj : t) key =
  match walk_proto_chain_entry obj key with
  | Some (DataProperty entry) -> Some entry.pe_value
  | Some (AccessorProperty _) -> None (* caller must invoke getter *)
  | None -> None

(** Walk the prototype chain looking for a string-keyed property entry. This is
    a fast path for GetNamedProperty that skips the key_of_string conversion
    (which tries int_of_string_opt on every call). *)
let rec walk_proto_chain_entry_string (obj : t) (key : Property.key) =
  match Property_map.get obj.properties key with
  | Some _ as r -> r
  | None -> (
      match obj.prototype with
      | Value.Object proto -> walk_proto_chain_entry_string proto key
      | _ -> None)

(* ================================================================== *)
(* Property access (named)                                             *)
(* ================================================================== *)

let get_property (obj : t) key =
  (* Special case: "length" for arrays *)
  match (key, obj.internal) with
  | "length", Array data -> Value.int data.arr_length
  | _ -> (
      let pkey = Property.key_of_string key in
      match walk_proto_chain obj pkey with
      | Some v -> v
      | None -> (
          match (key, obj.internal) with
          | "length", Function fn_data -> Value.int fn_data.fn_length
          | "name", Function fn_data -> Value.String fn_data.fn_name
          | _ -> Value.Undefined))

let rec set_property (obj : t) key (value : Value.t) =
  invalidate_regexp_caches_on_write obj key;
  let pkey = Property.key_of_string key in
  match pkey with
  | Property.Key_index idx -> set_element_internal obj idx value
  | _ -> (
      match Property_map.get obj.properties pkey with
      | Some (DataProperty entry) when Property.is_writable entry.pe_flags ->
          entry.pe_value <- value
      | _ ->
          let entry : Value.property_entry =
            DataProperty { pe_value = value; pe_flags = Property.default_flags }
          in
          Property_map.set obj.properties pkey entry;
          bump_property_version obj)

and set_element_internal (obj : t) idx (value : Value.t) =
  match obj.elements with
  | Dense arr -> (
      let len = Array.length arr in
      if idx >= 0 && idx < len then (
        arr.(idx) <- value;
        match obj.internal with
        | Array data ->
            if idx + 1 > data.arr_length then data.arr_length <- idx + 1
        | _ -> ())
      else if idx >= 0 && idx < len + sparse_threshold then (
        (* Grow dense array with geometric capacity to avoid O(n^2) append cost. *)
        let min_len = idx + 1 in
        let doubled = if len = 0 then 4 else len * 2 in
        let new_len = if doubled > min_len then doubled else min_len in
        let new_arr = Array.make new_len Value.Undefined in
        Array.blit arr 0 new_arr 0 len;
        new_arr.(idx) <- value;
        obj.elements <- Dense new_arr;
        (* Update array length if this is an Array *)
        match obj.internal with
        | Array data ->
            if min_len > data.arr_length then data.arr_length <- min_len
        | _ -> ())
      else
        (* Switch to sparse *)
        let tbl = Hashtbl.create 16 in
        Array.iteri
          (fun i v ->
            if not (Value.is_undefined v) then Hashtbl.replace tbl i v)
          arr;
        Hashtbl.replace tbl idx value;
        obj.elements <- Sparse tbl;
        match obj.internal with
        | Array data ->
            if idx + 1 > data.arr_length then data.arr_length <- idx + 1
        | _ -> ())
  | Sparse tbl -> (
      Hashtbl.replace tbl idx value;
      match obj.internal with
      | Array data ->
          if idx + 1 > data.arr_length then data.arr_length <- idx + 1
      | _ -> ())

let set_property_with_flags (obj : t) key (value : Value.t) flags =
  let pkey = Property.key_of_string key in
  let entry : Value.property_entry =
    DataProperty { pe_value = value; pe_flags = flags }
  in
  Property_map.set obj.properties pkey entry;
  bump_property_version obj

let has_own_property (obj : t) key =
  let pkey = Property.key_of_string key in
  match pkey with
  | Property.Key_index idx -> (
      match obj.elements with
      | Dense arr ->
          idx >= 0
          && idx < Array.length arr
          && not (Value.is_undefined arr.(idx))
      | Sparse tbl -> Hashtbl.mem tbl idx)
  | _ -> Property_map.has obj.properties pkey

let has_property (obj : t) key =
  let pkey = Property.key_of_string key in
  match walk_proto_chain obj pkey with Some _ -> true | None -> false

let set_prototype (obj : t) proto =
  obj.prototype <- proto;
  bump_property_version obj

let delete_property (obj : t) key =
  let pkey = Property.key_of_string key in
  match pkey with
  | Property.Key_index idx -> (
      match obj.elements with
      | Dense arr ->
          if idx >= 0 && idx < Array.length arr then (
            arr.(idx) <- Value.Undefined;
            true)
          else true
      | Sparse tbl ->
          Hashtbl.remove tbl idx;
          true)
  | _ -> (
      (* Check if property is configurable *)
      match Property_map.get obj.properties pkey with
      | Some (DataProperty entry) ->
          if Property.is_configurable entry.pe_flags then (
            ignore (Property_map.delete obj.properties pkey);
            bump_property_version obj;
            true)
          else false
      | Some (AccessorProperty entry) ->
          if Property.is_configurable entry.pe_flags then (
            ignore (Property_map.delete obj.properties pkey);
            bump_property_version obj;
            true)
          else false
      | None -> true (* Deleting non-existent property succeeds *))

(* ================================================================== *)
(* Property access (by key)                                            *)
(* ================================================================== *)

let get_by_key (obj : t) key =
  match walk_proto_chain obj key with
  | Some v -> v
  | None -> (
      match (key, obj.internal) with
      | Property.Key_string "length", Function fn_data ->
          Value.int fn_data.fn_length
      | Property.Key_string "name", Function fn_data ->
          Value.String fn_data.fn_name
      | _ -> Value.Undefined)

let set_by_key (obj : t) key (value : Value.t) =
  (match key with
  | Property.Key_string key_str -> invalidate_regexp_caches_on_write obj key_str
  | _ -> ());
  match key with
  | Property.Key_index idx -> set_element_internal obj idx value
  | _ -> (
      match Property_map.get obj.properties key with
      | Some (DataProperty entry) when Property.is_writable entry.pe_flags ->
          entry.pe_value <- value
      | _ ->
          let entry : Value.property_entry =
            DataProperty { pe_value = value; pe_flags = Property.default_flags }
          in
          Property_map.set obj.properties key entry;
          bump_property_version obj)

let has_by_key (obj : t) key =
  match walk_proto_chain obj key with Some _ -> true | None -> false

let delete_by_key (obj : t) key =
  match key with
  | Property.Key_index idx -> (
      match obj.elements with
      | Dense arr ->
          if idx >= 0 && idx < Array.length arr then (
            arr.(idx) <- Value.Undefined;
            true)
          else true
      | Sparse tbl ->
          Hashtbl.remove tbl idx;
          true)
  | _ -> (
      match Property_map.get obj.properties key with
      | Some (DataProperty entry) ->
          if Property.is_configurable entry.pe_flags then (
            ignore (Property_map.delete obj.properties key);
            bump_property_version obj;
            true)
          else false
      | Some (AccessorProperty entry) ->
          if Property.is_configurable entry.pe_flags then (
            ignore (Property_map.delete obj.properties key);
            bump_property_version obj;
            true)
          else false
      | None -> true)

(* ================================================================== *)
(* Element access (indexed)                                            *)
(* ================================================================== *)

let get_element (obj : t) idx =
  if idx < 0 then Value.Undefined
  else
    match obj.elements with
    | Dense arr -> if idx < Array.length arr then arr.(idx) else Value.Undefined
    | Sparse tbl -> (
        match Hashtbl.find_opt tbl idx with
        | Some v -> v
        | None -> Value.Undefined)

let set_element (obj : t) idx (value : Value.t) =
  set_element_internal obj idx value

let delete_element (obj : t) idx =
  match obj.elements with
  | Dense arr ->
      if idx >= 0 && idx < Array.length arr then (
        arr.(idx) <- Value.Undefined;
        true)
      else true
  | Sparse tbl ->
      Hashtbl.remove tbl idx;
      true

(* ================================================================== *)
(* Enumeration                                                         *)
(* ================================================================== *)

let own_property_keys (obj : t) =
  (* ES2024 order: integer indices ascending, then strings in insertion order,
     then symbols in insertion order *)
  let indices = ref [] in
  (match obj.elements with
  | Dense arr ->
      Array.iteri
        (fun i v ->
          if not (Value.is_undefined v) then
            indices := Property.Key_index i :: !indices)
        arr
  | Sparse tbl ->
      Hashtbl.iter (fun i _v -> indices := Property.Key_index i :: !indices) tbl);
  let sorted_indices =
    List.sort
      (fun a b ->
        match (a, b) with
        | Property.Key_index a, Property.Key_index b -> Int.compare a b
        | _ -> 0)
      !indices
  in
  let named_keys = Property_map.keys obj.properties in
  (* Separate strings and symbols *)
  let string_keys = ref [] in
  let symbol_keys = ref [] in
  List.iter
    (fun key ->
      match key with
      | Property.Key_string _ -> string_keys := key :: !string_keys
      | Property.Key_symbol _ -> symbol_keys := key :: !symbol_keys
      | Property.Key_index _ -> () (* Already handled *))
    named_keys;
  sorted_indices @ List.rev !string_keys @ List.rev !symbol_keys

let own_string_keys (obj : t) =
  let keys = own_property_keys obj in
  List.filter_map
    (fun key ->
      match key with
      | Property.Key_index i -> Some (string_of_int i)
      | Property.Key_string s -> (
          (* Check if enumerable *)
          match Property_map.get obj.properties key with
          | Some (DataProperty entry) when Property.is_enumerable entry.pe_flags
            ->
              Some s
          | Some (AccessorProperty entry)
            when Property.is_enumerable entry.pe_flags ->
              Some s
          | _ -> None)
      | Property.Key_symbol _ -> None)
    keys

(* ================================================================== *)
(* Array helpers                                                       *)
(* ================================================================== *)

let array_length (obj : t) =
  match obj.internal with Array data -> data.arr_length | _ -> 0

let set_array_length (obj : t) new_len =
  match obj.internal with
  | Array data ->
      (if new_len < data.arr_length then
         (* Truncate *)
         match obj.elements with
         | Dense arr ->
             if new_len < Array.length arr then
               let new_arr = Array.sub arr 0 new_len in
               obj.elements <- Dense new_arr
         | Sparse tbl ->
             let to_remove = ref [] in
             Hashtbl.iter
               (fun i _v -> if i >= new_len then to_remove := i :: !to_remove)
               tbl;
             List.iter (Hashtbl.remove tbl) !to_remove);
      data.arr_length <- new_len;
      bump_property_version obj
  | _ -> ()

(* ================================================================== *)
(* Object status                                                       *)
(* ================================================================== *)

let is_extensible (obj : t) = obj.extensible
let prevent_extensions (obj : t) = obj.extensible <- false

let entry_flags (entry : Value.property_entry) =
  match entry with
  | DataProperty { pe_flags; _ } -> pe_flags
  | AccessorProperty { pe_flags; _ } -> pe_flags

let is_sealed (obj : t) =
  if obj.extensible then false
  else
    let all_non_configurable = ref true in
    Property_map.iter
      (fun _key (entry : Value.property_entry) ->
        if Property.is_configurable (entry_flags entry) then
          all_non_configurable := false)
      obj.properties;
    !all_non_configurable

let is_frozen (obj : t) =
  if obj.extensible then false
  else
    let all_frozen = ref true in
    Property_map.iter
      (fun _key (entry : Value.property_entry) ->
        let flags = entry_flags entry in
        match entry with
        | DataProperty _ ->
            if Property.is_configurable flags || Property.is_writable flags then
              all_frozen := false
        | AccessorProperty _ ->
            if Property.is_configurable flags then all_frozen := false)
      obj.properties;
    !all_frozen

(* ================================================================== *)
(* Property definition helpers                                         *)
(* ================================================================== *)

(** Set a named property with specific flags via Property.key. *)
let set_by_key_with_flags (obj : t) key (value : Value.t) flags =
  match key with
  | Property.Key_index idx ->
      (* For indexed properties, just store data (flags ignored for dense) *)
      set_element_internal obj idx value
  | _ ->
      let entry : Value.property_entry =
        DataProperty { pe_value = value; pe_flags = flags }
      in
      Property_map.set obj.properties key entry;
      bump_property_version obj

(** Define an accessor property. *)
let define_accessor_property (obj : t) key ~(get : Value.t) ~(set : Value.t)
    flags =
  let pkey = Property.key_of_string key in
  let entry : Value.property_entry =
    AccessorProperty { pe_get = get; pe_set = set; pe_flags = flags }
  in
  Property_map.set obj.properties pkey entry;
  bump_property_version obj

(** Define an accessor property by Property.key. *)
let define_accessor_by_key (obj : t) key ~(get : Value.t) ~(set : Value.t) flags
    =
  let entry : Value.property_entry =
    AccessorProperty { pe_get = get; pe_set = set; pe_flags = flags }
  in
  Property_map.set obj.properties key entry;
  bump_property_version obj

(** OrdinaryDefineOwnProperty — ES2024 10.1.6 Simplified version: validates
    constraints and applies the property descriptor. Returns [true] on success,
    [false] if the operation is rejected. *)
let define_own_property (obj : t) key (desc : Value.property_entry) : bool =
  let current = Property_map.get obj.properties key in
  match current with
  | None ->
      (* No existing property — create if extensible *)
      if not obj.extensible then false
      else (
        Property_map.set obj.properties key desc;
        bump_property_version obj;
        true)
  | Some current_entry ->
      let current_flags = entry_flags current_entry in
      let desc_flags = entry_flags desc in
      if not (Property.is_configurable current_flags) then
        if
          (* Non-configurable: cannot make configurable *)
          Property.is_configurable desc_flags
        then false
        else
          match (current_entry, desc) with
          | DataProperty cur, DataProperty d ->
              if not (Property.is_writable cur.pe_flags) then
                (* Non-writable, non-configurable: can't change value or make writable *)
                if Property.is_writable d.pe_flags then false
                else if not (Value.same_value cur.pe_value d.pe_value) then
                  false
                else true
              else (
                (* Writable but non-configurable: can change value and writable *)
                Property_map.set obj.properties key desc;
                bump_property_version obj;
                true)
          | AccessorProperty _, AccessorProperty _ ->
              (* Non-configurable accessor: cannot change get/set *)
              false
          | DataProperty _, AccessorProperty _
          | AccessorProperty _, DataProperty _ ->
              (* Cannot convert type if non-configurable *)
              false
      else (
        (* Configurable: any change is allowed *)
        Property_map.set obj.properties key desc;
        bump_property_version obj;
        true)

(** Get the property descriptor for an own property — ES2024 10.1.5. Returns the
    raw property_entry if found. *)
let get_own_property_descriptor (obj : t) key : Value.property_entry option =
  get_own_entry obj key

(* ================================================================== *)
(* Internal slots                                                      *)
(* ================================================================== *)

let internal_slots (obj : t) = obj.internal
let property_version (obj : t) = obj.property_version

(* ================================================================== *)
(* Identity hash                                                       *)
(* ================================================================== *)

let hash (obj : t) =
  if obj.hash_code = 0 then (
    obj.hash_code <- !next_hash;
    incr next_hash);
  obj.hash_code
