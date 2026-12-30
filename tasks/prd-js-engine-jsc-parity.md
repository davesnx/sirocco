# PRD: JS Engine to JavaScriptCore-Speed Parity

## 1) Objective

Build a fully functioning JavaScript engine that is spec-correct for supported features and reaches JavaScriptCore-class performance on the local benchmark suite, with measurable progress each iteration.

## 2) Product Outcomes

- Correctness: stable behavior across implemented language/runtime features with regression safety.
- Performance: sustained reduction in runtime and allocation overhead on hot benchmarks.
- Developer velocity: repeatable optimize-measure-validate loop with documented decisions.

## 3) Success Metrics

- Correctness
  - 0 known correctness regressions introduced by perf work.
  - Test pass rate trend improves every release wave.
- Performance
  - Primary target: `regexp_match` runtime within <= 1.2x JavaScriptCore median.
  - Guard targets stay in-band while improving primary target:
    - `dispatch`
    - `property_access`
    - `function_call`
    - `closure_capture`
    - `array_push`
    - `class_creation`
- Stability
  - Benchmark CV stays low enough to make decisions (prefer <= 2% on stable benches).

## 4) Scope

### In Scope

- VM dispatch and inline-cache optimization.
- Builtin fast paths and cache policy tuning.
- Bytecode generation/lowering improvements that reduce opcode and allocation pressure.
- Benchmark tooling, profiling, and report automation.

### Out of Scope

- Large speculative rewrites without benchmark evidence.
- Feature additions unrelated to correctness or performance goals.

## 5) Constraints

- Every optimization must be benchmark-verified and net-positive.
- Any regression in guard benchmarks requires rollback or redesign.
- Keep semantic behavior correct; no shortcuts that violate observable JS semantics.

## 6) Iteration Protocol

Each loop iteration should:

1. Select one highest-priority unchecked item from the task document.
2. Implement minimal change set.
3. Run targeted benchmarks first.
4. Run full suite for retained changes.
5. Run cross-runtime compare and archive report path.
6. Update task and review notes with accepted/reverted changes.

## 7) Milestones

- M1: Measurement reliability and benchmark noise controls.
- M2: Primary hot-path IC and call/property overhead reduction.
- M3: RegExp and string builtin hotspot optimization.
- M4: Cross-benchmark balancing and long-tail cleanup.
- M5: Parity hardening and release-quality stability.

## 8) Risks

- Benchmark noise can hide regressions or false wins.
- IC complexity can increase maintenance burden.
- Overfitting to one benchmark can hurt general performance.

## 9) Mitigations

- Require repeat runs for major decisions.
- Keep guard benchmarks mandatory in every wave.
- Prefer small changes and immediate rollback for regressions.

## 10) Exit Criteria

- Engine behavior is stable and feature-complete for targeted workloads.
- Primary and guard benchmarks meet target bands for at least three consecutive validated waves.
- Documentation and task tracking reflect reproducible path to current performance level.
