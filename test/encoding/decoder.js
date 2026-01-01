const encoder = TextEncoder();
const decoder = TextDecoder();

console.log("TextDecoder encoding:", decoder.encoding);

const encoded = encoder.encode("Hello");
const decoded = decoder.decode(encoded);
console.log("Decoded:", decoded);

