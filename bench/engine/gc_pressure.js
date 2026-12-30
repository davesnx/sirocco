// bench/engine/gc_pressure.js — Allocate and discard many objects
// Tests: Object creation + GC throughput, measures allocation pressure

// --- Short-lived objects ---
var kept = 0;
for (let i = 0; i < 20000; i++) {
  let obj = { a: i, b: i + 1, c: i + 2 };
  kept += obj.a + obj.b + obj.c;
}

// --- Array churn ---
for (let i = 0; i < 5000; i++) {
  let arr = [i, i + 1, i + 2, i + 3, i + 4];
  kept += arr[0];
}

// --- Mixed allocation: objects + closures ---
function makeObj(i) {
  return { value: i, toString: function() { return "" + i; } };
}
for (let i = 0; i < 5000; i++) {
  let obj = makeObj(i);
  kept += obj.value;
}

// --- Linked list build/traverse (long-lived + short-lived mix) ---
var head = null;
for (let i = 0; i < 2000; i++) {
  head = { value: i, next: head };
}
var node = head;
var listSum = 0;
while (node !== null) {
  listSum += node.value;
  node = node.next;
}
var listExpected = (1999 * 2000) / 2;
if (listSum !== listExpected) throw new Error("list: expected " + listExpected + ", got " + listSum);
