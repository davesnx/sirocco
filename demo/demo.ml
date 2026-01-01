(* This file demonstrates OxCaml-specific features for learning and debugging.

  Run with: dune exec ./demo/demo.exe --watch
*)
open Base
open Stdio

(*
   1. LIST COMPREHENSIONS

   OxCaml adds Python/Haskell-style comprehensions for lists and arrays.
   Syntax: [ expr for var = start to end when condition ]
*)

let demo_list_comprehensions () =
  printf "\n=== List Comprehensions ===\n";

  (* Simple: squares from 1 to 5 *)
  let squares = [ x * x for x = 1 to 5 ] in
  printf "Squares 1-5: %s\n"
    (String.concat ~sep:", " (List.map squares ~f:Int.to_string));

  (* With filter: even numbers only *)
  let even_squares = [ x * x for x = 1 to 10 when x % 2 = 0 ] in
  printf "Even squares: %s\n"
    (String.concat ~sep:", " (List.map even_squares ~f:Int.to_string));

  (* Nested: Pythagorean triples *)
  let triples =
    [
      (a, b, c)
      for a = 1 to 10
      for b = a to 10
      for c = b to 10
      when (a * a) + (b * b) = c * c
    ]
  in
  printf "Pythagorean triples (1-10):\n";
  List.iter triples ~f:(fun (a, b, c) -> printf "  (%d, %d, %d)\n" a b c)

(*
   2. ARRAY COMPREHENSIONS

   Same syntax but with [| |] for arrays.
*)

let demo_array_comprehensions () =
  printf "\n=== Array Comprehensions ===\n";

  (* Cartesian product with 'and' - all combinations *)
  let combinations =
    [| (x, y) for x in [| "a"; "b"; "c" |] and y in [| 1; 2; 3 |] |]
  in
  printf "All combinations (and): ";
  Array.iter combinations ~f:(fun (s, n) -> printf "(%s,%d) " s n);
  printf "\n";

  (* Nested 'for' also produces cartesian product *)
  let product = [| (x, y) for x in [| 1; 2 |] for y in [| 10; 20 |] |] in
  printf "Cartesian product (for): ";
  Array.iter product ~f:(fun (a, b) -> printf "(%d,%d) " a b);
  printf "\n";

  (* Downto iteration *)
  let countdown = [ x for x = 5 downto 1 ] in
  printf "Countdown: %s\n"
    (String.concat ~sep:", " (List.map countdown ~f:Int.to_string))

(*
   3. LABELED TUPLES

   Tuples with named fields - like lightweight records without type declaration.
   Syntax: (~label: value, ~label2: value2)
   Access via pattern matching.
*)

let demo_labeled_tuples () =
  printf "\n=== Labeled Tuples ===\n";

  (* Create a labeled tuple - no type declaration needed! *)
  let point = (~x:3.0, ~y:4.0) in

  (* Access fields via pattern matching *)
  let ~x, ~y = point in
  printf "Point: x=%.1f, y=%.1f\n" x y;

  (* Calculate distance *)
  let distance = Float.sqrt ((x *. x) +. (y *. y)) in
  printf "Distance from origin: %.2f\n" distance;

  (* Labeled tuples in functions - use pattern in parameter *)
  let make_person name age = (~name, ~age) in
  let person = make_person "Alice" 30 in
  let ~name, ~age = person in
  printf "Person: %s, age %d\n" name age;

  (* Punning: when variable name matches label *)
  let name = "Bob" in
  let age = 25 in
  let bob = (~name, ~age) in
  (* Same as (~name: name, ~age: age) *)
  let ~name, ~age = bob in
  printf "Bob: %s, age %d\n" name age

(*
   4. IMMUTABLE ARRAYS

   Arrays that cannot be modified after creation.
   Provides safety guarantees at compile time.
   Syntax: [:elem1; elem2; ...:] for literals, .:() for indexing

   MUTABLE ARRAYS [| |]:
   - Can be modified: arr.(i) <- value
   - Aliasing hazards - multiple references can mutate same array
   - Not thread-safe without synchronization
   - Must defensively copy when sharing

   IMMUTABLE ARRAYS [: :]:
   - Cannot be modified after creation (compile-time enforced)
   - Safe to share - no aliasing hazards
   - Thread-safe by construction
   - No defensive copying needed
   - Can be safely passed across thread boundaries (portable)
*)

let demo_immutable_arrays () =
  printf "\n=== Immutable Arrays ===\n";

  (* === Syntax comparison === *)
  printf "Syntax comparison:\n";

  (* Mutable array *)
  let mutable_arr = [| 1; 2; 3; 4; 5 |] in
  printf "  Mutable:   [| 1; 2; 3; 4; 5 |] -> arr.(0) = %d\n" mutable_arr.(0);

  (* Immutable array *)
  let immutable_arr : int iarray = [: 1; 2; 3; 4; 5 :] in
  printf "  Immutable: [:1; 2; 3; 4; 5:] -> arr.:(0) = %d\n" immutable_arr.:(0);

  (* === Mutation difference === *)
  printf "\nMutation:\n";
  mutable_arr.(0) <- 100;
  printf "  Mutable arr.(0) <- 100: arr.(0) = %d (modified!)\n" mutable_arr.(0);
  printf "  Immutable arr.:(0) <- 100: COMPILE ERROR (cannot modify)\n";

  (* === Operations === *)
  printf "\nOperations:\n";
  let sum = Iarray.fold immutable_arr ~init:0 ~f:( + ) in
  printf "  Iarray.fold: sum = %d\n" sum;

  let doubled = Iarray.map immutable_arr ~f:(fun x -> x * 2) in
  printf "  Iarray.map (*2): ";
  Iarray.iter doubled ~f:(fun x -> printf "%d " x);
  printf "\n";

  (* === GC METRICS: Defensive copying === *)
  printf "\n--- GC Comparison: Sharing arrays safely ---\n";

  let size = 1000 in
  let iterations = 100 in

  (* Use Gc.allocated_bytes for cumulative allocation tracking *)
  let measure_bytes name f =
    Stdlib.Gc.full_major ();
    Stdlib.Gc.compact ();
    let before = Stdlib.Gc.allocated_bytes () in
    let result = f () in
    let after = Stdlib.Gc.allocated_bytes () in
    let bytes_allocated = after -. before in
    printf "  %s: %.0f bytes allocated\n" name bytes_allocated;
    result
  in

  (* With mutable arrays, you often need defensive copies to prevent aliasing bugs *)
  let mutable_sum =
    measure_bytes "Mutable (defensive copy)" (fun () ->
        let original = Array.init size ~f:(fun i -> i) in
        let copies =
          Array.init iterations ~f:(fun _ ->
              (* Must copy to safely "share" - receiver might mutate! *)
              Array.copy original)
        in
        (* Sum first elements to use the copies *)
        Array.fold copies ~init:0 ~f:(fun acc arr -> acc + arr.(0)))
  in

  (* With immutable arrays, sharing is free - no copies needed *)
  let immutable_sum =
    measure_bytes "Immutable (safe share)" (fun () ->
        let original : int iarray = Iarray.init size ~f:(fun i -> i) in
        let shares =
          Array.init iterations ~f:(fun _ ->
              (* Safe to share directly - cannot be mutated! No copy needed! *)
              original)
        in
        (* Sum first elements *)
        Array.fold shares ~init:0 ~f:(fun acc arr -> acc + arr.:(0)))
  in

  printf "  Results: mutable=%d, immutable=%d (should match)\n" mutable_sum
    immutable_sum;
  printf "  Mutable: %d copies × %d elements = massive allocation\n" iterations
    size;
  printf "  Immutable: 1 array shared %d times = minimal allocation\n"
    iterations;

  (* === Thread safety note === *)
  printf "\nThread safety:\n";
  printf "  Mutable arrays need locks for concurrent access\n";
  printf "  Immutable arrays are inherently thread-safe (portable mode)\n"

(*
   5. LOCAL VALUES (stack allocation)

   The 'local_' keyword allocates values on the stack instead of heap.

   GLOBAL VALUES (default):
   - Heap allocated
   - GC tracked and managed
   - Can escape anywhere - return, store in data structures, closures
   - Lifetime managed by garbage collector

   LOCAL VALUES (local_):
   - Stack allocated - no GC involvement
   - Zero GC pressure - cleaned up when function returns
   - CANNOT escape their defining scope (compile-time enforced)
   - Perfect for intermediate computations in hot loops

   LIMITATIONS of local values:
   - Cannot return a local value from a function
   - Cannot store in heap-allocated data structures
   - Cannot capture in closures that escape
   - Only primitives (int, float, bool) extracted from locals can escape
   - Use 'exclave_' to explicitly return a local (advanced)
*)

let demo_local_values () =
  printf "\n=== Local Values ===\n";

  (* === Basic usage === *)
  printf "Basic usage:\n";

  (* Local tuple - stack allocated, compute and return primitive *)
  let compute_sum () : int =
    let local_ pair = (100, 200) in
    (* Stack allocated! *)
    let a, b = pair in
    a + b (* int is immediate, can escape *)
  in
  printf "  local_ tuple sum: %d\n" (compute_sum ());

  (* Local in pattern matching *)
  let get_first () : int =
    let local_ triple = (1, 2, 3) in
    match triple with x, _, _ -> x (* x is int, escapes fine *)
  in
  printf "  local_ triple first: %d\n" (get_first ());

  (* === Limitations === *)
  printf "\nLimitations (compile-time enforced):\n";
  printf "  ✗ Cannot return local value: 'let local_ x = ... in x'\n";
  printf "  ✗ Cannot store in list/array: 'let local_ x = 1 in [x]'\n";
  printf "  ✗ Cannot capture in escaping closure\n";
  printf
    "  ✓ CAN return primitives extracted from local: 'let (a,_) = local_pair \
     in a'\n";

  (* === GC METRICS === *)
  printf "\n--- GC Comparison: Hot loop allocations ---\n";

  let iterations = 10_000 in

  (* Helper to measure allocations *)
  let measure_bytes name f =
    Stdlib.Gc.full_major ();
    Stdlib.Gc.compact ();
    let before = Stdlib.Gc.allocated_bytes () in
    let result = f () in
    let after = Stdlib.Gc.allocated_bytes () in
    let bytes_allocated = after -. before in
    printf "  %s: %.0f bytes allocated\n" name bytes_allocated;
    result
  in

  (* Force heap allocation by storing tuples in array *)
  let storage = Array.create ~len:iterations (0, 0) in

  (* Global allocation - tuples must be heap allocated to store *)
  let global_sum =
    measure_bytes "Global (heap alloc) " (fun () ->
        for i = 0 to iterations - 1 do
          storage.(i) <- (i, i + 1) (* Must heap allocate to store in array *)
        done;
        let sum = ref 0 in
        for i = 0 to iterations - 1 do
          let a, b = storage.(i) in
          sum := !sum + a + b
        done;
        !sum)
  in

  (* Local allocation - compute directly, no storage needed *)
  let results = Array.create ~len:iterations 0 in

  let local_sum =
    measure_bytes "Local (stack alloc) " (fun () ->
        for i = 0 to iterations - 1 do
          let local_ pair = (i, i + 1) in
          (* Stack allocated! *)
          let a, b = pair in
          results.(i) <- a + b (* Only store the primitive result *)
        done;
        let sum = ref 0 in
        for i = 0 to iterations - 1 do
          sum := !sum + results.(i)
        done;
        !sum)
  in

  printf "  Results: global=%d, local=%d (should match)\n" global_sum local_sum;
  printf "  Global: must heap-allocate tuples to store them\n";
  printf "  Local: compute on stack, only store primitive results\n"

(*
   6. MODE ANNOTATIONS

   OxCaml has modes that track how values can be used:
   - local: cannot escape current region
   - global: can be used anywhere (default)
   - unique: has single owner
   - portable: can cross thread boundaries

   Syntax: (value @ mode) or (param @ mode) in function signatures
*)

let demo_mode_annotations () =
  printf "\n=== Mode Annotations ===\n";

  (* Local mode annotation on a binding *)
  let use_local_annotation () : int =
    let nums @ local = (10, 20) in
    let a, b = nums in
    a + b
  in
  printf "Local annotation result: %d\n" (use_local_annotation ());

  (* Mode annotations document intent and enable compiler optimizations *)
  printf "Modes help the compiler optimize memory and ensure safety.\n"

(*
   7. UNBOXED TUPLES

   Unboxed tuples avoid heap allocation - values are passed in registers.
   Syntax: #(a, b) for creation and destructuring.

   BOXED TUPLES (a, b):
   - Heap allocated - creates a block on the OCaml heap
   - GC tracked - garbage collector needs to manage it
   - Pointer indirection - accessing requires dereferencing
   - Can escape - can be stored in data structures, returned freely
   - Polymorphic - works with any types

   UNBOXED TUPLES #(a, b):
   - Zero allocation - values passed directly in CPU registers
   - No GC pressure - nothing for garbage collector to track
   - Direct access - no pointer indirection
   - Cannot escape easily - must be immediately destructured
   - Performance critical - great for hot loops, parallel code

   Used in performance-critical code like Parallel.fork_join2:
     val fork_join2 : t -> (t -> 'a) -> (t -> 'b) -> #('a * 'b)
                                                      ^^^^^^^^
                                                      unboxed return!
*)

let demo_unboxed_tuples () =
  printf "\n=== Unboxed Tuples ===\n";

  (* Helper to measure allocations *)
  let measure_allocs name f =
    Stdlib.Gc.full_major ();
    (* Clean slate *)
    let before = Stdlib.Gc.minor_words () in
    let result = f () in
    let after = Stdlib.Gc.minor_words () in
    let words_allocated = after -. before in
    printf "  %s: %.0f words allocated\n" name words_allocated;
    result
  in

  (* Regular tuple - heap allocated, GC tracked *)
  let boxed = (1, 2) in
  let a, b = boxed in
  printf "Boxed tuple: (%d, %d)\n" a b;
  printf "  -> Heap allocated, GC tracked, pointer indirection\n";

  (* Unboxed tuple - no allocation, values in registers *)
  let #(x, y) = #(10, 20) in
  printf "Unboxed tuple: #(%d, %d)\n" x y;
  printf "  -> Zero allocation, values in CPU registers directly\n";

  (* Unboxed triples, quads, etc. *)
  let #(p, q, r) = #(1, 2, 3) in
  printf "Unboxed triple: #(%d, %d, %d)\n" p q r;

  (* === GC METRICS: Show the difference! === *)
  printf "\n--- GC Allocation Comparison (10,000 iterations) ---\n";

  let iterations = 10_000 in

  (* Force allocation by storing in array (prevents optimizer from eliding) *)
  let boxed_array = Array.create ~len:iterations (0, 0) in
  let unboxed_results = Array.create ~len:iterations 0 in

  (* Measure boxed tuple allocations - store in array to force heap allocation *)
  let boxed_sum =
    measure_allocs "Boxed tuples  " (fun () ->
        for i = 0 to iterations - 1 do
          boxed_array.(i) <- (i, i + 1) (* Must allocate - stored in array *)
        done;
        let sum = ref 0 in
        for i = 0 to iterations - 1 do
          let a, b = boxed_array.(i) in
          sum := !sum + a + b
        done;
        !sum)
  in

  (* Measure unboxed tuple allocations - compute directly, no storage needed *)
  let unboxed_sum =
    measure_allocs "Unboxed tuples" (fun () ->
        for i = 0 to iterations - 1 do
          let #(a, b) = #(i, i + 1) in
          (* No allocation - values in registers *)
          unboxed_results.(i) <- a + b
        done;
        let sum = ref 0 in
        for i = 0 to iterations - 1 do
          sum := !sum + unboxed_results.(i)
        done;
        !sum)
  in

  printf "  Results: boxed=%d, unboxed=%d (should match)\n" boxed_sum
    unboxed_sum;
  printf "  Note: Boxed tuples must be heap-allocated to store in arrays!\n";

  (* Why it matters: Parallel.fork_join2 returns #('a * 'b)
     Every fork/join would allocate a tuple without this optimization.
     In parallel code that's called millions of times, this adds up! *)
  printf "\nWhy unboxed matters for parallelism:\n";
  printf "  fork_join2 returns #('a * 'b) - no allocation per join!\n";
  printf "  In hot parallel code, avoiding allocation is critical.\n"

(*
   8. PARALLELISM (fork_join)

   OxCaml provides safe parallelism via the Parallel module.
   fork_join splits work across threads and joins the results.
   The type system ensures data races are impossible.

   KEY FEATURES:
   - fork_join2/3/4/5: run N tasks in parallel, collect results
   - Returns unboxed tuple #('a * 'b) - zero allocation per join!
   - Type system prevents data races at compile time
   - Work-stealing scheduler for efficient load balancing

   WHY UNBOXED RETURNS MATTER:
   - Parallel fib(15) makes ~610 fork_join calls
   - Boxed return: 610 tuple allocations = GC pressure
   - Unboxed return: 0 allocations = smooth parallel execution
*)

(* 'parallel' library

   Parallel Fibonacci - classic fork/join example:

   let rec fib parallel n =
     match n with
     | 0 | 1 -> 1
     | n ->
       let #(a, b) =
         Parallel.fork_join2 parallel
           (fun parallel -> fib parallel (n - 1))
           (fun parallel -> fib parallel (n - 2))
       in
       a + b
*)

let () =
  demo_list_comprehensions ();
  demo_array_comprehensions ();
  demo_labeled_tuples ();
  demo_immutable_arrays ();
  demo_local_values ();
  demo_mode_annotations ();
  demo_unboxed_tuples ()
(* demo_parallelism () *)
