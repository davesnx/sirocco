// bench/engine/json_parse.js — JSON.parse and JSON.stringify throughput
// Tests: JSON parsing, serialization, object traversal

// --- JSON.parse small objects ---
var smallJson = '{"name":"test","value":42,"active":true}';
var parsed = 0;
for (let i = 0; i < 5000; i++) {
  let obj = JSON.parse(smallJson);
  parsed += obj.value;
}
if (parsed !== 210000) throw new Error("parse small: expected 210000, got " + parsed);

// --- JSON.stringify ---
var obj = { name: "benchmark", values: [1, 2, 3, 4, 5], nested: { a: 1, b: 2 } };
var totalLen = 0;
for (let i = 0; i < 5000; i++) {
  let s = JSON.stringify(obj);
  totalLen += s.length;
}

// --- JSON round-trip ---
var data = {
  users: [],
};
for (let i = 0; i < 100; i++) {
  data.users.push({ id: i, name: "user" + i, score: i * 10 });
}
var jsonStr = JSON.stringify(data);
var trips = 0;
for (let i = 0; i < 500; i++) {
  let parsed = JSON.parse(jsonStr);
  let restr = JSON.stringify(parsed);
  trips += restr.length;
}
