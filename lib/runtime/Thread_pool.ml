(** Thread Pool - Worker threads for blocking I/O operations

    Provides a fixed pool of worker threads that execute blocking operations
    (like file I/O) and post completion callbacks back to the main event loop.

    OxCaml features used:
    - [@zero_alloc] on pending_count and completion_count using atomic counters
*)

type work_item = {
  work : unit -> unit;
  callback_id : int;
}

(* Configuration *)
let num_workers = 4  (* Fixed pool size *)

(* Work queue protected by mutex *)
let work_queue : work_item Queue.t = Queue.create ()
let queue_mutex = Stdlib.Mutex.create ()
let queue_condition = Stdlib.Condition.create ()

(* Atomic counter for zero-alloc pending count *)
let pending_counter = Stdlib.Atomic.make 0

(* Completion queue - results ready for main thread *)
let completion_queue : int Queue.t = Queue.create ()
let completion_mutex = Stdlib.Mutex.create ()

(* Atomic counter for zero-alloc completion count *)
let completion_counter = Stdlib.Atomic.make 0

(* Shutdown flag *)
let shutdown = ref false

(* I/O backend for wakeup - set during init *)
let io_backend : Io_backend.t option ref = ref None

(* Worker thread function *)
let worker_loop () =
  while not !shutdown do
    (* Get work item *)
    Stdlib.Mutex.lock queue_mutex;
    while Queue.is_empty work_queue && not !shutdown do
      Stdlib.Condition.wait queue_condition queue_mutex
    done;

    let item =
      if !shutdown then None
      else Queue.dequeue work_queue
    in
    Stdlib.Mutex.unlock queue_mutex;

    match item with
    | None -> ()
    | Some { work; callback_id } ->
        (* Decrement pending counter now that work is dequeued *)
        Stdlib.Atomic.decr pending_counter;

        (* Execute the blocking work *)
        (try work () with _ -> ());

        (* Post completion to main thread *)
        Stdlib.Mutex.lock completion_mutex;
        Queue.enqueue completion_queue callback_id;
        Stdlib.Atomic.incr completion_counter;
        Stdlib.Mutex.unlock completion_mutex;

        (* Wake up the event loop *)
        (match !io_backend with
         | Some backend -> Io_backend.wakeup backend
         | None -> ())
  done

(* Worker threads *)
let workers : Thread.t array ref = ref [||]

let init backend =
  io_backend := Some backend;
  shutdown := false;
  workers := Array.init num_workers ~f:(fun _ ->
    Thread.create worker_loop ()
  )

let submit ~work ~callback_id =
  Stdlib.Mutex.lock queue_mutex;
  Queue.enqueue work_queue { work; callback_id };
  Stdlib.Atomic.incr pending_counter;
  Stdlib.Condition.signal queue_condition;
  Stdlib.Mutex.unlock queue_mutex

let drain_completions () =
  Stdlib.Mutex.lock completion_mutex;
  let items = Queue.to_list completion_queue in
  let count = Queue.length completion_queue in
  Queue.clear completion_queue;
  (* Decrement counter by the number of items drained *)
  for _ = 1 to count do
    Stdlib.Atomic.decr completion_counter
  done;
  Stdlib.Mutex.unlock completion_mutex;
  items

let shutdown_pool () =
  shutdown := true;

  (* Wake up all workers *)
  Stdlib.Mutex.lock queue_mutex;
  Stdlib.Condition.broadcast queue_condition;
  Stdlib.Mutex.unlock queue_mutex;

  (* Wait for workers to finish *)
  Array.iter !workers ~f:Thread.join;
  workers := [||]

(* Zero-alloc count functions using atomic counters *)
let[@zero_alloc] pending_count () =
  Stdlib.Atomic.get pending_counter

let[@zero_alloc] completion_count () =
  Stdlib.Atomic.get completion_counter
