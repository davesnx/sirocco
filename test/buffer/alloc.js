const buf1 = Buffer.alloc(10);
console.log("Buffer.alloc(10) length:", buf1.length);

const buf2 = Buffer.alloc(5, 65); // Fill with 'A'
console.log("Buffer.alloc(5, 65):", buf2.toString());

