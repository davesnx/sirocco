// bench/engine/property_access.js — Property lookup patterns
// Tests: GetProperty, SetProperty with various access patterns

// --- Monomorphic: same shape every time ---
var obj = { x: 1, y: 2, z: 3 };
var sum = 0;
for (let i = 0; i < 50000; i++) {
  sum += obj.x + obj.y + obj.z;
}
if (sum !== 300000) throw new Error("mono: expected 300000, got " + sum);

// --- Polymorphic: 3 different shapes ---
var shapes = [
  { a: 1, b: 2 },
  { a: 3, c: 4 },
  { a: 5, b: 6, c: 7 },
];
var sum2 = 0;
for (let i = 0; i < 30000; i++) {
  let o = shapes[i % 3];
  sum2 += o.a;
}
if (sum2 !== 90000) throw new Error("poly: expected 90000, got " + sum2);

// --- Megamorphic: many different shapes ---
var megaObjects = [];
for (let i = 0; i < 50; i++) {
  let o = {};
  // Each object has unique set of properties to create unique shape
  for (let j = 0; j <= i; j++) {
    o["prop" + j] = j;
  }
  o.target = i;
  megaObjects.push(o);
}
var sum3 = 0;
for (let i = 0; i < 10000; i++) {
  sum3 += megaObjects[i % 50].target;
}

// --- Property set ---
var target = {};
for (let i = 0; i < 10000; i++) {
  target.x = i;
}
if (target.x !== 9999) throw new Error("set: expected 9999, got " + target.x);

// --- Deep prototype chain lookup ---
var base = { inherited: 42 };
var mid = Object.create(base);
var leaf = Object.create(mid);
var sum4 = 0;
for (let i = 0; i < 20000; i++) {
  sum4 += leaf.inherited;
}
if (sum4 !== 840000) throw new Error("proto: expected 840000, got " + sum4);
