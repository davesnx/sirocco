(** Insertion-ordered property map.

    Implementation: hashtable for O(1) lookup + doubly-linked list for
    insertion-order traversal. Deletion leaves tombstones in the linked list
    (marked by setting key to None) to avoid pointer patching in the common
    case; they are lazily cleaned up.

    This is the standard approach used by V8, SpiderMonkey, and brimstone. *)

type 'a node = {
  mutable key : Property.key option; (* None = tombstone *)
  mutable value : 'a;
  mutable prev : 'a node option;
  mutable next : 'a node option;
}

module Key_hash = struct
  type t = Property.key

  let equal = Property.key_equal
  let hash = Property.key_hash
end

module Table = Hashtbl.Make (Key_hash)

type 'a t = {
  table : 'a node Table.t;
  mutable head : 'a node option;
  mutable tail : 'a node option;
  mutable length : int;
  mutable tombstones : int; (* reserved for future compaction *)
}
[@@warning "-69"]

let create () =
  {
    table = Table.create 8;
    head = None;
    tail = None;
    length = 0;
    tombstones = 0;
  }

let get t key =
  match Table.find_opt t.table key with
  | Some node -> Some node.value
  | None -> None

let has t key = Table.mem t.table key

let set t key value =
  match Table.find_opt t.table key with
  | Some node ->
      (* Update existing — preserves insertion order *)
      node.value <- value
  | None ->
      (* Insert new at tail *)
      let node = { key = Some key; value; prev = t.tail; next = None } in
      (match t.tail with
      | Some tail -> tail.next <- Some node
      | None -> t.head <- Some node);
      t.tail <- Some node;
      Table.replace t.table key node;
      t.length <- t.length + 1

let unlink_node t node =
  (match node.prev with
  | Some prev -> prev.next <- node.next
  | None -> t.head <- node.next);
  (match node.next with
  | Some next -> next.prev <- node.prev
  | None -> t.tail <- node.prev);
  node.prev <- None;
  node.next <- None

let delete t key =
  match Table.find_opt t.table key with
  | Some node ->
      Table.remove t.table key;
      unlink_node t node;
      node.key <- None;
      t.length <- t.length - 1;
      true
  | None -> false

let length t = t.length

let iter_nodes f t =
  let node = ref t.head in
  while !node <> None do
    let n = Option.get !node in
    (match n.key with Some key -> f key n | None -> ());
    (* Skip tombstones *)
    node := n.next
  done

let keys t =
  let acc = ref [] in
  iter_nodes (fun key _node -> acc := key :: !acc) t;
  List.rev !acc

let values t =
  let acc = ref [] in
  iter_nodes (fun _key node -> acc := node.value :: !acc) t;
  List.rev !acc

let iter f t = iter_nodes (fun key node -> f key node.value) t

let fold f t init =
  let acc = ref init in
  iter_nodes (fun key node -> acc := f key node.value !acc) t;
  !acc
