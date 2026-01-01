const encoder = TextEncoder();
const decoder = TextDecoder();

const original = "The quick brown fox";
const enc = encoder.encode(original);
const dec = decoder.decode(enc);
console.log("Original:", original);
console.log("After encode/decode:", dec);
console.log("Match:", original === dec);

