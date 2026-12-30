(** Temporary register allocator for the bytecode compiler.

    Manages allocation of temporary registers beyond the fixed local registers.
    Temporaries are stack-allocated in strict LIFO order (the most recently
    allocated register must be released first).

    Register layout in a stack frame:
    {v
      locals:       r0, r1, ..., r(N-1)    — assigned by scope analysis
      temporaries:  rN, rN+1, ...           — allocated/released here
    v}

    All registers are encoded as local register indices via
    {!Instruction.encode_local}. *)

type t

val create : num_local_registers:int -> t
(** Create an allocator with [num_local_registers] fixed locals. Temporaries
    start at index [num_local_registers]. *)

val allocate : t -> Instruction.register
(** Allocate a fresh temporary register. Returns an encoded local register
    index.
    @raise Failure if too many registers are allocated. *)

val allocate_consecutive : t -> int -> Instruction.register
(** [allocate_consecutive t n] allocates [n] consecutive temporary registers and
    returns the first one. The remaining [n-1] registers follow sequentially. *)

val release : t -> Instruction.register -> unit
(** Release a temporary register. Must be called in LIFO order. No-op if the
    register is not a temporary (i.e., its index < num_local_registers). *)

val max_allocated : t -> int
(** High-water mark: the maximum number of registers (locals + temporaries) that
    were allocated at any point. Used to set [num_registers] on the compiled
    function. *)

val is_temporary : t -> Instruction.register -> bool
(** Returns [true] if the register is a temporary (not a fixed local). *)

val is_empty : t -> bool
(** Returns [true] if no temporaries are currently allocated. *)
