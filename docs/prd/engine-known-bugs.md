# Engine Known Bugs & Limitations

## Status: Living Document
## Last Updated: 2026-03-12
## Discovered during: Phase 10 (Optimization & Benchmarking)

---

## Overview

This document catalogs all known bugs, missing features, and wrong-result issues in the sirocco bytecode engine. Bugs were discovered through benchmark development, code review, and systematic analysis of the VM, compiler, analyzer, and builtins.

**Severity levels:**
- **P0 — Crash**: OCaml `failwith`/assertion failure instead of JS error. The process dies.
- **P1 — Wrong Result**: Code runs but produces incorrect output silently.
- **P2 — Missing Feature**: Unimplemented opcode/feature returns `undefined` or no-ops.
- **P3 — Edge Case**: Correct in common cases, wrong in specific corner cases.
- **P4 — Performance**: Correctness is fine, but unnecessarily slow.

---

## 1. VM Dispatch (`lib/engine/vm/vm.ml`)

### BUG-VM-001: Scope corruption when multiple closure-returning functions coexist [P1]

**File**: `lib/engine/vm/vm.ml` (scope chain interaction)  
**Reproduction**: Any script with 2+ function declarations that return closures capturing variables from their parent scope.

```javascript
function makeAdder(x) { return function(y) { return x + y; }; }
function level1() { var a = 1; return function() { return a; }; }
// Now call makeAdder — closures return NaN instead of correct values
var f = makeAdder(5);
f(0); // NaN (should be 5)
```

**Root cause**: Likely a scope chain index collision in the analyzer/compiler when multiple functions with captured variables exist in the same script scope. The second function declaration shifts scope slot assignments, corrupting the first function's captured variable offsets.

**Impact**: High — affects any non-trivial program with multiple closures. Benchmark `closure_capture.js` had to be simplified to a single closure-returning function.

**Workaround**: Wrap each independent closure section in its own IIFE, or ensure only one closure-returning function per scope.

---

### BUG-VM-002: DupScope is a no-op — `for(let)` loop closures share scope [P1]

**File**: `lib/engine/vm/vm.ml:1734-1736`

```javascript
var funcs = [];
for (let i = 0; i < 3; i++) { funcs.push(function() { return i; }); }
funcs[0](); // Returns 3, should return 0
```

**Root cause**: The `DupScope` opcode (which should create a fresh scope copy per iteration for `let`-scoped loops) is a no-op. All closures capture the same mutable scope.

**Impact**: Medium — classic "closure in loop" pattern produces wrong results. Benchmarks use `var` to avoid this.

---

### BUG-VM-003: CallVarargs ignores receiver and args [P1]

**File**: `lib/engine/vm/vm.ml:1238-1250`  
Spread calls `f(...args)` execute with `this:undefined` and `args:[]`.

---

### BUG-VM-004: ConstructVarargs returns empty object [P1]

**File**: `lib/engine/vm/vm.ml:1291-1298`  
`new Foo(...args)` produces `{}` without calling the constructor.

---

### BUG-VM-005: RestParameter creates empty array [P1]

**File**: `lib/engine/vm/vm.ml:1801-1806`  
`function f(a, ...rest)` — `rest` is always `[]`.

---

### BUG-VM-006: CopyDataProperties (object spread) is a no-op [P1]

**File**: `lib/engine/vm/vm.ml:1571-1577`  
`{...source}` silently drops all spread properties. Rest destructuring `let {a, ...rest} = obj` produces `rest = {}`.

---

### BUG-VM-007: Loose equality missing Object-to-primitive coercion [P1]

**File**: `lib/engine/vm/vm.ml:2005-2028`  
`[1] == 1` returns `false` (should be `true`). Missing `ToPrimitive` calls in abstract equality.

---

### BUG-VM-008: Add for Object+Object skips ToPrimitive [P1]

**File**: `lib/engine/vm/vm.ml:259-273`  
`{} + {}` may produce `NaN` instead of `"[object Object][object Object]"`.

---

### BUG-VM-009: ToObject discards primitive value [P3]

**File**: `lib/engine/vm/vm.ml:1068-1073`  
`/* TODO: proper wrapper objects */` — boxing a primitive creates an empty object with no internal slot.

---

### BUG-VM-010: Dense array treats stored `undefined` as hole [P3]

**File**: `lib/engine/value/js_object.ml:216-218`  
`0 in [undefined]` returns `false` (should be `true`). No distinction between "hole" and explicit `undefined`.

---

### BUG-VM-011: Primitive property reads for BigInt/Symbol return undefined [P3]

**File**: `lib/engine/vm/vm.ml:1361-1363`  
`Symbol().description` and `BigInt(1).toString()` return `undefined` — autoboxing only exists for string/number/boolean.

---

### BUG-VM-012: TDZ check uses Undefined as sentinel [P3]

**File**: `lib/engine/vm/vm.ml:1769-1786`  
A binding initialized to `undefined` could theoretically trigger a false TDZ error. In practice unlikely due to store ordering.

---

### BUG-VM-013: CallMaybeEval / CallMaybeEvalVarargs produce undefined [P2]

**File**: `lib/engine/vm/vm.ml:1251-1261`  
`eval("code")` returns `undefined`. Also reads an extra operand that may cause bytecode misalignment.

---

### BUG-VM-014: PushWithScope ignores the object [P2]

**File**: `lib/engine/vm/vm.ml:1725-1727`  
`with(obj) { ... }` does not bind `obj`'s properties as scope variables.

---

### BUG-VM-015: GetSuperConstructor returns undefined [P2]

**File**: `lib/engine/vm/vm.ml:1807-1809`  
`super()` in derived constructors gets `undefined` as the super constructor.

---

### BUG-VM-016: Super property access is a no-op [P2]

**File**: `lib/engine/vm/vm.ml:1526-1532`  
`super.foo`, `super[key]` reads return `undefined`, writes are silently lost.

---

### BUG-VM-017: Private properties are no-ops [P2]

**File**: `lib/engine/vm/vm.ml:1556-1562`  
`this.#field` reads/writes do nothing.

---

### BUG-VM-018: Iterator protocol opcodes are no-ops [P2]

**File**: `lib/engine/vm/vm.ml:1875-1882`  
`for...of`, spread, and iterable destructuring produce no iterations. Array destructuring works by coincidence through separate bytecodes, but `Map`, `Set`, generators do not iterate.

---

### BUG-VM-019: Generator/Promise/Async opcodes are no-ops [P2]

**File**: `lib/engine/vm/vm.ml:1884-1891`  
`async function`, `function*`, `async function*`, `yield`, `await`, `new Promise()`, `Promise.resolve()` — none have runtime implementations.

---

### BUG-VM-020: NewAsyncClosure / NewGenerator / NewAsyncGenerator produce undefined [P2]

**File**: `lib/engine/vm/vm.ml:1694-1698`  
These opcode handlers set the result to `Undefined`.

---

### BUG-VM-021: Class opcodes (NewClass, NewAccessor, NewPrivateSymbol) are no-ops [P2]

**File**: `lib/engine/vm/vm.ml:1825-1831`

---

### BUG-VM-022: GetMethod is a no-op [P2]

**File**: `lib/engine/vm/vm.ml:1578-1584`  
Affects iterator protocol and `Symbol.toPrimitive` lookups.

---

## 2. Bytecode Compiler (`lib/engine/bytecode/generator.ml`)

### BUG-GEN-001: Compound member assignment with computed key crashes [P0]

**File**: `lib/engine/bytecode/generator.ml:800`  
`obj[expr] += 5` → `failwith "TODO: compound member assignment with computed key"`

---

### BUG-GEN-002: Update expressions on member expressions crash [P0]

**File**: `lib/engine/bytecode/generator.ml:867`  
`obj.x++` or `arr[i]--` → `failwith "TODO: gen_update_expression for member expressions"`

**Impact**: Benchmark `function_call.js` crashes due to this (`obj.increment()` calls methods that use `this.value += 1` which the compiler sees as member update).

---

### BUG-GEN-003: Spread in new/optional-chain calls crashes [P0]

**File**: `lib/engine/bytecode/generator.ml:1019, 1460`  
`new Foo(...args)` or `obj?.method(...args)` → `failwith`

---

### BUG-GEN-004: Private names in object literals crash [P0]

**File**: `lib/engine/bytecode/generator.ml:1144`

---

### BUG-GEN-005: Methods with numeric/BigInt keys crash [P0]

**File**: `lib/engine/bytecode/generator.ml:1184`  
`{ 0() {} }` → `failwith`

---

### BUG-GEN-006: BigInt/private key in destructuring crash [P0]

**File**: `lib/engine/bytecode/generator.ml:1624`

---

### BUG-GEN-007: Class binding has no vm_location [P0]

**File**: `lib/engine/bytecode/generator.ml:328-329`  
Class declarations fail with `failwith "Generator: binding 'ClassName' has no vm_location"`.

**Impact**: Benchmark `class_creation.js` originally used `class` syntax and crashed. Rewritten to use prototype-based constructors.

---

### BUG-GEN-008: Register allocator LIFO violation on IIFE patterns [P0]

**File**: `lib/engine/bytecode/register_allocator.ml:41-45`  
Certain IIFE patterns (`(function(x) { return x; })(expr)`) trigger `failwith "Register_allocator.release: expected r-N but got rM (LIFO violation)"`.

**Impact**: Benchmark `closure_capture.js` could not use IIFE-wrapped sections. The LIFO register allocator can't handle certain expression nesting patterns.

---

### BUG-GEN-009: Array spread elements silently dropped [P1]

**File**: `lib/engine/bytecode/generator.ml:1090`  
`[...arr]` discards the spread source. `/* TODO: implement spread via iterator protocol */`

---

### BUG-GEN-010: Array rest destructuring collects nothing [P1]

**File**: `lib/engine/bytecode/generator.ml:1586`  
`let [a, ...rest] = [1,2,3]` → `rest` is `[]`.

---

### BUG-GEN-011: Tagged templates produce undefined [P2]

**File**: `lib/engine/bytecode/generator.ml:1365-1369`

---

### BUG-GEN-012: new.target not implemented [P2]

**File**: `lib/engine/bytecode/generator.ml:1485-1486`  
Always `undefined` inside constructors.

---

### BUG-GEN-013: Class expressions/declarations produce undefined [P2]

**File**: `lib/engine/bytecode/generator.ml:1283-1286, 1664`  
`/* TODO: full class compilation */`

---

### BUG-GEN-014: Compound member assignment emits malformed bytecode [P0]

**File**: `lib/engine/bytecode/generator.ml:798-799`  
The constant index for the property name is computed but discarded (`ignore name_ci`), then `GetNamedProperty` is emitted with wrong operand count.

---

## 3. Scope Analysis (`lib/engine/analyzer/`)

### BUG-SCOPE-001: Duplicate `let`/`const` declarations silently succeed [P1]

**File**: `lib/engine/analyzer/scope.ml:416-417`  
`let x = 1; let x = 2;` in same block — no SyntaxError raised. Returns existing binding.

---

### BUG-SCOPE-002: Destructured function parameters all get index 0 [P3]

**File**: `lib/engine/analyzer/analyze.ml:385-392`  
Only simple `IdentifierPattern` params get correct indices. Destructured params all claim index 0.

---

### BUG-SCOPE-003: Catch body missing block hoisting [P3]

**File**: `lib/engine/analyzer/analyze.ml:725-738`  
`let`/`const`/`class` in catch blocks may not be pre-declared.

---

## 4. Builtins (`lib/engine/builtins/`)

### BUG-BUILTIN-001: eval() throws "not supported" [P2]

**File**: `lib/engine/builtins/global_functions.ml:156-159`

---

### BUG-BUILTIN-002: Function() constructor throws [P2]

**File**: `lib/engine/builtins/intrinsics.ml:79-85`

---

### BUG-BUILTIN-003: Intl constructors crash with OCaml exception [P0]

**File**: `lib/engine/intl/intl_stubs.ml:13-29`  
Uses `failwith` instead of `Js_throw`. The process crashes rather than throwing a catchable JS error.

---

### BUG-BUILTIN-004: RegExp Symbol methods are stubs [P2]

**File**: `lib/engine/builtins/regexp_prototype.ml:7-10`  
`String.prototype.match/replace/search/split` may not work through Symbol protocol.

**Impact**: Benchmark `regexp_match.js` fails with "undefined is not a function" because `str.match(re)` tries to call `re[Symbol.match]()` which is not implemented.

---

### BUG-BUILTIN-005: Missing global constructors/objects [P2]

Not registered in `register_globals`:
- `Symbol`, `Map`, `Set`, `WeakMap`, `WeakSet`, `WeakRef`
- `Promise`, `Proxy`, `Reflect`
- `Date`, `ArrayBuffer`, all TypedArray constructors
- `encodeURI`, `decodeURI`, `encodeURIComponent`, `decodeURIComponent`
- `globalThis`

---

### BUG-BUILTIN-006: Value.to_number/to_string crash on BigInt/Symbol [P0]

**File**: `lib/engine/value/value.ml:314-315, 481`  
Uses `failwith` (OCaml crash) instead of returning a JS TypeError. Builtins calling these directly get an uncaught OCaml exception.

---

## 5. Regexp (`lib/engine/regexp/`)

### BUG-REGEXP-001: Multi-byte Unicode treated as individual bytes [P1]

**File**: `lib/engine/regexp/regexp_matcher.ml:97-100`  
`/* TODO: Handle UTF-16 surrogates / full Unicode properly */`. Emojis and CJK characters are split into bytes.

---

## 6. Writer (`lib/engine/bytecode/writer.ml`)

### BUG-WRITER-001: Forward jump patching is O(n) per patch [P4]

**File**: `lib/engine/bytecode/writer.ml:134-139`  
Copies entire buffer for each forward jump fixup. O(n*m) for large functions.

---

## Summary

| Severity | Count | Description |
|----------|-------|-------------|
| **P0 — Crash** | 11 | `failwith` in compiler (member `+=`, `++/--`, spread, classes, Intl), register LIFO, Value.to_number |
| **P1 — Wrong Result** | 9 | Scope corruption, varargs, rest params, spread, loose equality, duplicate `let`, array holes, Unicode regex |
| **P2 — Missing Feature** | 14 | Generators, async/await, promises, classes, iterators, super, private fields, eval, tagged templates, Symbol, Date, Map/Set |
| **P3 — Edge Case** | 4 | ToObject, TDZ sentinel, destructured params, catch hoisting |
| **P4 — Performance** | 1 | Writer jump patching |

### Benchmarks Affected

| Benchmark | Bug(s) | Workaround Applied |
|-----------|--------|-------------------|
| `function_call.js` | BUG-GEN-002 (member `++`) | **SKIPPED** — cannot work around compiler crash |
| `regexp_match.js` | BUG-BUILTIN-004 (Symbol.match) | **SKIPPED** — `str.match()` requires Symbol protocol |
| `closure_capture.js` | BUG-VM-001 (scope corruption) | Simplified to single closure-returning function |
| `class_creation.js` | BUG-GEN-007, BUG-GEN-013 | Rewritten with prototype-based constructors |
| All benchmarks | BUG-VM-002 (DupScope) | Use `var` instead of `let` in for-loops |

### Recommended Fix Order

**Phase A — Unblock benchmarks (1-2 days)**
1. BUG-GEN-002: Member update expressions (`obj.x++`)
2. BUG-BUILTIN-004: RegExp Symbol.match/replace
3. BUG-VM-001: Scope corruption with multiple closure functions

**Phase B — Correctness fundamentals (1 week)**
4. BUG-VM-002: DupScope for `let` loop scoping
5. BUG-VM-005: Rest parameters
6. BUG-VM-006: Object spread (CopyDataProperties)
7. BUG-GEN-009: Array spread
8. BUG-VM-003/004: Varargs calls
9. BUG-SCOPE-001: Duplicate `let` detection

**Phase C — Feature completeness (2-4 weeks)**
10. BUG-VM-018: Iterator protocol
11. BUG-VM-019: Generators + async/await
12. BUG-VM-021: Class compilation
13. BUG-BUILTIN-005: Missing globals (Map, Set, Promise, Date, Symbol)
14. BUG-BUILTIN-001/002: eval() + Function()
