// bench/engine/array_push.js — Array growth and element access
// Tests: array creation, push, indexed get/set, length

// --- Array.push growth ---
var arr = [];
for (let i = 0; i < 10000; i++) {
  arr.push(i);
}
if (arr.length !== 10000) throw new Error("push length: expected 10000, got " + arr.length);

// --- Indexed read ---
var sum = 0;
for (let i = 0; i < arr.length; i++) {
  sum += arr[i];
}
var expected = (9999 * 10000) / 2;
if (sum !== expected) throw new Error("read sum: expected " + expected + ", got " + sum);

// --- Indexed write ---
for (let i = 0; i < arr.length; i++) {
  arr[i] = arr[i] * 2;
}
if (arr[5000] !== 10000) throw new Error("write: expected 10000, got " + arr[5000]);

// --- Array literal creation ---
var created = 0;
for (let i = 0; i < 5000; i++) {
  let a = [1, 2, 3, 4, 5];
  created += a[2];
}
if (created !== 15000) throw new Error("literal: expected 15000, got " + created);

// --- Array.from / spread ---
var src = [1, 2, 3, 4, 5, 6, 7, 8, 9, 10];
var copies = 0;
for (let i = 0; i < 2000; i++) {
  let copy = Array.from(src);
  copies += copy.length;
}
if (copies !== 20000) throw new Error("from: expected 20000, got " + copies);
