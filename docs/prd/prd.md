# Sirocco Engine PRD — Project Overview

## Status: Draft
## Last Updated: 2026-03-11

---

## 1. Executive Summary

Sirocco is currently a Node.js-compatible JavaScript runtime written in OxCaml that embeds Apple's JavaScriptCore (JSC) as its execution engine. This project replaces the JSC dependency with a **from-scratch JavaScript engine written in OCaml**, turning sirocco from a "JSC wrapper" into a fully self-contained runtime.

The new engine is modeled after [brimstone](https://github.com/Hans-Halverson/brimstone) (a ~100K-line Rust JS engine passing >97% of test262) and informed by the architectural lessons of JavaScriptCore's multi-tier execution pipeline.

## 2. Motivation

- **Remove the JSC dependency**: JSC on Linux requires WebKitGTK (`-ljavascriptcoregtk-4.1`), a heavy system dependency with ABI differences from macOS's native JSC framework. The current C stubs contain platform-specific workarounds for Linux JSC quirks (e.g., `_Bool` vs `int` return types, missing property access on exceptions).
- **Full control over the engine**: Owning the engine allows optimization of the OCaml-JS boundary (currently all values cross an FFI via `nativeint`), custom GC integration, and engine-level features like serialized heap snapshots.
- **OCaml as a strength**: OCaml's algebraic data types, pattern matching, and native compiler are well-suited to building interpreters and compilers. The `flow_parser` (Meta's JS parser) is already written in OCaml.
- **Learning from JSC and brimstone**: JSC's architecture proves that starting with a bytecode interpreter is correct — the LLInt tier already achieves ~4ns/bytecode. Brimstone demonstrates that a single-person Rust engine can reach >97% spec conformance. OCaml's expressiveness should yield a more compact implementation.

## 3. Architecture Overview

```
                     ┌──────────────────────────────────┐
                     │          sirocco binary           │
                     │         (bin/sirocco.ml)          │
                     └──────────┬───────────────────────┘
                                │
              ┌─────────────────┼──────────────────┐
              │                 │                   │
     ┌────────▼──────┐  ┌──────▼───────┐  ┌───────▼──────┐
     │   apis/       │  │  runtime/    │  │   engine/    │
     │  (Node.js     │  │ (event loop, │  │  (NEW: JS    │
     │   compat)     │  │  timer wheel,│  │   engine)    │
     │               │  │  thread pool)│  │              │
     └───────────────┘  └─────────────-┘  └──────────────┘
                                                │
              ┌─────────────────┬───────────────┼──────────────────┐
              │                 │               │                  │
     ┌────────▼──────┐ ┌───────▼──────┐ ┌──────▼──────┐ ┌────────▼──────┐
     │   parser/     │ │  bytecode/   │ │   vm/       │ │  builtins/    │
     │  (flow_parser │ │ (compiler +  │ │ (register   │ │  (ES2024      │
     │   + bridge)   │ │  instruction │ │  VM + stack │ │   stdlib)     │
     │               │ │  set)        │ │  frames)    │ │               │
     └───────────────┘ └──────────────┘ └─────────────┘ └───────────────┘
              │                                                │
     ┌────────▼──────┐                                ┌────────▼──────┐
     │   ast/        │                                │  unicode/     │
     │  (internal    │                                │ (uucp/uunf + │
     │   JS AST)     │                                │  ICU4X FFI)  │
     └───────────────┘                                └───────────────┘
```

### What Changes

| Component | Before (JSC) | After (Engine) |
|-----------|-------------|----------------|
| `lib/jsc/` | C FFI to JavaScriptCore | **Removed** (replaced by `lib/engine/`) |
| `lib/engine/` | Does not exist | **New**: parser, bytecode compiler, VM, builtins, GC |
| `lib/runtime/` | Calls `JSC.Context`, `JSC.Value`, `JSC.Object` | Calls `Engine.Context`, `Engine.Value`, `Engine.Object` |
| `lib/apis/` | Uses `JSC.Object.make_function_with_callback` | Uses `Engine.register_native_function` |
| `bin/sirocco.ml` | Creates `JSC.Context.t` via `Runtime.create` | Creates `Engine.Context.t` via `Runtime.create` |

### What Stays the Same

The runtime layer is preserved:
- **Event_loop** (timer wheel, I/O polling, thread pool)
- **Io_backend** (epoll/kqueue abstraction)
- **Timer_wheel** (hierarchical timing wheel with `int64#` unboxed timestamps)
- **Thread_pool** (4-thread worker pool)
- **Callback_registry** (pre-allocated callback storage)
- **All API implementations** (Console, Timers, Process, Fs, Path, URL, Events, Encoding, Buffer, Net, DNS, HTTP, Child_process, Performance) — updated to use the new engine API instead of JSC

## 4. Integration Strategy

The engine exposes a public interface that mirrors the current `JSC` module signature. This allows a gradual migration:

```ocaml
(* lib/engine/engine.mli — mirrors lib/jsc/JSC.mli *)
module Context : sig
  type t
  val create : unit -> t
  val release : t -> unit
  val global_object : t -> Object.t
end

module Value : sig
  type t
  val is_undefined : t -> bool
  val is_null : t -> bool
  val is_boolean : t -> bool
  val is_number : t -> bool
  val is_string : t -> bool
  val is_object : t -> bool
  val to_bool : Context.t -> t -> bool
  val to_number : Context.t -> t -> float
  val to_string : Context.t -> t -> string
  val make_undefined : Context.t -> t
  val make_null : Context.t -> t
  val make_bool : Context.t -> bool -> t
  val make_number : Context.t -> float -> t
  val make_string : Context.t -> string -> t
  val protect : Context.t -> t -> unit
  val unprotect : Context.t -> t -> unit
end

module Object : sig
  type t
  val make : Context.t -> t
  val get_property : Context.t -> t -> string -> Value.t
  val set_property : Context.t -> t -> string -> Value.t -> unit
  val has_property : Context.t -> t -> string -> bool
  val get_property_at_index : Context.t -> t -> int -> Value.t
  val set_property_at_index : Context.t -> t -> int -> Value.t -> unit
  val make_function_with_callback :
    Context.t -> string option -> (Context.t -> Value.t array -> Value.t) -> t
  val call_as_function :
    Context.t -> t -> ?this_obj:t -> Value.t array -> (Value.t, Value.t) result
  val is_function : Context.t -> t -> bool
  val make_array : Context.t -> Value.t array -> t
  val is_array : Context.t -> t -> bool
end

val eval : Context.t -> string -> (Value.t, Exception.t) result
```

**Migration path**: Once the engine interface is stable, each API module's `register` function is updated to call `Engine.*` instead of `JSC.*`. The `runtime/` layer swaps `JSC.Context.t` for `Engine.Context.t`. The `jsc` opam package can be retained as an optional backend for comparison/benchmarking.

## 5. Key Design Decisions

| Decision | Choice | Rationale |
|----------|--------|-----------|
| Parser | `flow_parser` via opam | Production-grade OCaml JS parser; avoids rewriting ~18K lines |
| Value representation | Tagged OCaml variant (initially) | Idiomatic, debuggable; NaN-box later if profiling demands it |
| GC | OCaml native GC (initially) | JSC lesson: don't sacrifice compiler simplicity for GC throughput |
| Bytecode | Register-based (V8 Ignition / brimstone style) | Proven design; efficient dispatch; matches JSC's architecture |
| Strings | WTF-8 via `wtf8` opam package | JS requires unpaired surrogates; reuses `flow_parser` dependency |
| Unicode (core) | `uucp` + `uunf` + `uuseg` (pure OCaml) | No FFI overhead on hot path; Unicode 17.0 |
| Unicode (Intl) | ICU4X via C FFI | Designed for ECMA-402; only option for locale-aware operations |
| BigInt | `zarith` opam package | Arbitrary-precision integers; GMP-backed |
| Concurrency | OCaml 5 domains (future) | For background JIT compilation |

## 6. Phase Breakdown

Each phase has its own detailed PRD in the [workplace plans folder](../../.workplace/plans/):

| Phase | Document | Summary |
|-------|----------|---------|
| 1 | [phase-01-parser-frontend.md](../../.workplace/plans/phase-01-parser-frontend_PLAN.md) | flow_parser integration, AST translation, scope analysis |
| 2 | [phase-02-values-memory.md](../../.workplace/plans/phase-02-values-memory_PLAN.md) | Value type, object model, string representation, GC strategy |
| 3 | [phase-03-bytecode-compiler.md](../../.workplace/plans/phase-03-bytecode-compiler_PLAN.md) | Instruction set, bytecode generator, constant tables |
| 4 | [phase-04-vm.md](../../.workplace/plans/phase-04-vm_PLAN.md) | VM dispatch loop, stack frames, abstract operations |
| 5 | [phase-05-builtins.md](../../.workplace/plans/phase-05-builtins_PLAN.md) | ES2024 standard library (Object through Proxy) |
| 6 | [phase-06-regexp.md](../../.workplace/plans/phase-06-regexp_PLAN.md) | RegExp parser, compiler, backtracking matcher |
| 7 | [phase-07-modules.md](../../.workplace/plans/phase-07-modules_PLAN.md) | Source text modules, linking, dynamic import |
| 8 | [phase-08-unicode-intl.md](../../.workplace/plans/phase-08-unicode-intl_PLAN.md) | uucp/uunf/uuseg integration + ICU4X C FFI for Intl |
| 9 | [phase-09-testing-conformance.md](../../.workplace/plans/phase-09-testing-conformance_PLAN.md) | test262 runner, snapshot tests, CI strategy |
| 10 | [phase-10-optimization.md](../../.workplace/plans/phase-10-optimization_PLAN.md) | Serialized heap, inline caches, NaN-boxing, JIT roadmap |
| 11 | [phase-11-typescript-support.md](../../.workplace/plans/phase-11-typescript-support_PLAN.md) | TypeScript/TSX type erasure, JSX desugaring, TS module resolution |

## 7. Timeline

| Phase | Duration | Cumulative | Milestone |
|-------|----------|-----------|-----------|
| 1 | 2-3 weeks | 3 weeks | Parse any JS file, print AST |
| 2 | 3-4 weeks | 7 weeks | Value system, objects allocatable |
| 3 | 6-8 weeks | 15 weeks | Compile JS to bytecode |
| 4 | 4-5 weeks | 20 weeks | Execute `console.log("hello")` |
| 5 (P0-P1) | 6-8 weeks | 28 weeks | Core builtins, ~50% test262 |
| 6 | 3-4 weeks | 32 weeks | RegExp works |
| 7 | 2-3 weeks | 35 weeks | `import`/`export` works |
| 8 | 2-6 weeks | 39 weeks | Full Unicode, Intl basics |
| 9 | Ongoing | — | Continuous test262 improvement |
| 10 | Open-ended | — | Performance optimization |
| 11 | 2-3 weeks | 41 weeks | `.ts`/`.tsx` files execute |

## 8. References

- **Brimstone**: https://github.com/Hans-Halverson/brimstone (cloned at `~/.brimstone`)
- **flow_parser**: https://opam.ocaml.org/packages/flow_parser/
- **ICU4X**: https://github.com/unicode-org/icu4x
- **JavaScriptCore speculation article**: https://webkit.org/blog/10308/speculation-in-javascriptcore/
- **ECMAScript 2024 spec**: https://tc39.es/ecma262/
- **test262**: https://github.com/nicolo-ribaudo/tc39-test262-copilot
