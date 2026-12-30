// bench/engine/function_call.js — Function call overhead
// Tests: Call, Ret, NewClosure, argument passing

// --- Simple function call ---
function add(a, b) {
  return a + b;
}
var sum = 0;
for (let i = 0; i < 50000; i++) {
  sum = add(sum, 1);
}
if (sum !== 50000) throw new Error("simple: expected 50000, got " + sum);

// --- Recursive function (fibonacci) ---
function fib(n) {
  if (n < 2) return n;
  return fib(n - 1) + fib(n - 2);
}
var result = fib(20);
if (result !== 6765) throw new Error("fib: expected 6765, got " + result);

// --- Higher-order function ---
function applyN(f, x, n) {
  let result = x;
  for (let i = 0; i < n; i++) {
    result = f(result);
  }
  return result;
}
var doubled = applyN(function(x) { return x + 1; }, 0, 20000);
if (doubled !== 20000) throw new Error("higher: expected 20000, got " + doubled);

// --- Method calls ---
var obj = {
  value: 0,
  increment: function() { this.value += 1; },
  getValue: function() { return this.value; },
};
for (let i = 0; i < 20000; i++) {
  obj.increment();
}
if (obj.getValue() !== 20000) throw new Error("method: expected 20000, got " + obj.getValue());

// --- Arrow functions / closures ---
function makeCounter() {
  let count = 0;
  return {
    inc: function() { count += 1; },
    get: function() { return count; },
  };
}
var counter = makeCounter();
for (let i = 0; i < 20000; i++) {
  counter.inc();
}
if (counter.get() !== 20000) throw new Error("closure: expected 20000, got " + counter.get());
