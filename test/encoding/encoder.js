const encoder = TextEncoder();
console.log("TextEncoder encoding:", encoder.encoding);

const encoded = encoder.encode("Hello");
console.log("Encoded 'Hello':", encoded);
console.log("As array:", Array.from(encoded));

