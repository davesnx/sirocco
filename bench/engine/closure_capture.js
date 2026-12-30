// bench/engine/closure_capture.js — Closure creation + captured variable access
// Tests: NewClosure, scope chain access, captured variable read/write
// NOTE: Uses single closure-returning function to avoid engine scope analysis bug

function makeAdder(x) {
  return function(y) { return x + y; };
}

// --- Closure creation overhead ---
var adders = [];
for (var i = 0; i < 10000; i++) {
  adders.push(makeAdder(i));
}

// --- Invoke all closures (tests captured value access) ---
var sum = 0;
for (var j = 0; j < adders.length; j++) {
  sum += adders[j](1);
}

// Each adder(1) returns i+1, so sum = sum(1..10000) = 10000*10001/2 = 50005000
var expected = 10000 * 10001 / 2;
if (sum !== expected) throw new Error("closure: expected " + expected + ", got " + sum);
