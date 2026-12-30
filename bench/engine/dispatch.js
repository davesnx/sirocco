// bench/engine/dispatch.js — Raw dispatch loop overhead
// Tests the core interpreter loop speed with minimal value operations
// Primarily exercises: LoadImmediate, Add, LessThan, JumpIfFalse, Jump
var sum = 0;
for (let i = 0; i < 100000; i++) {
  sum = sum + 1;
}
// Verify correctness
if (sum !== 100000) throw new Error("dispatch: expected 100000, got " + sum);
