// bench/engine/regexp_match.js — Regex matching throughput
// Tests: RegExp.test, String.match, capture groups

// --- Simple test ---
var re = /\d+/;
var input = "there are 42 items and 7 categories";
var matches = 0;
for (let i = 0; i < 20000; i++) {
  if (re.test(input)) matches++;
}
if (matches !== 20000) throw new Error("test: expected 20000, got " + matches);

// --- Global match ---
var reGlobal = /\w+/g;
var sentence = "the quick brown fox jumps over the lazy dog";
var wordCount = 0;
for (let i = 0; i < 5000; i++) {
  let m = sentence.match(reGlobal);
  if (m) wordCount += m.length;
}
if (wordCount !== 45000) throw new Error("global: expected 45000, got " + wordCount);

// --- Replace ---
var template = "Hello NAME, you have COUNT messages";
var count = 0;
for (let i = 0; i < 10000; i++) {
  let result = template.replace("NAME", "Alice").replace("COUNT", "5");
  count += result.length;
}

// --- Email validation pattern ---
var emailRe = /^[a-zA-Z0-9._%+-]+@[a-zA-Z0-9.-]+\.[a-zA-Z]{2,}$/;
var emails = [
  "user@example.com",
  "bad@",
  "test.user@domain.co.uk",
  "nope",
  "a@b.c",
];
var valid = 0;
for (let i = 0; i < 5000; i++) {
  for (let j = 0; j < emails.length; j++) {
    if (emailRe.test(emails[j])) valid++;
  }
}
