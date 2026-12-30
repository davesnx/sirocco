// bench/engine/string_concat.js — String concatenation and operations
// Tests: string +, template literals, string methods

// --- Simple concatenation (this is O(n^2) without rope strings) ---
var s = "";
for (let i = 0; i < 3000; i++) {
  s += "x";
}
if (s.length !== 3000) throw new Error("concat length: expected 3000, got " + s.length);

// --- Template literal concatenation ---
var t = "";
for (let i = 0; i < 3000; i++) {
  t = "" + t + "y";
}
if (t.length !== 3000) throw new Error("template length: expected 3000, got " + t.length);

// --- String comparison ---
var a = "hello world test string";
var b = "hello world test string";
var matches = 0;
for (let i = 0; i < 20000; i++) {
  if (a === b) matches++;
}
if (matches !== 20000) throw new Error("compare: expected 20000, got " + matches);

// --- Number to string conversion ---
var strs = 0;
for (let i = 0; i < 10000; i++) {
  let s = "" + i;
  strs += s.length;
}

// --- String.indexOf ---
var haystack = "the quick brown fox jumps over the lazy dog";
var found = 0;
for (let i = 0; i < 10000; i++) {
  if (haystack.indexOf("fox") !== -1) found++;
}
if (found !== 10000) throw new Error("indexOf: expected 10000, got " + found);
