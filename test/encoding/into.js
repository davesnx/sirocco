const encoder = TextEncoder();
const dest = [0, 0, 0, 0, 0, 0, 0, 0, 0, 0];
const result = encoder.encodeInto("Hi!", dest);
console.log("encodeInto result:", result);
console.log("Destination array:", dest);

