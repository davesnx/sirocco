const buf1 = Buffer.from("Hello World");
console.log("Buffer.from('Hello World'):", buf1.toString());
console.log("length:", buf1.length);
console.log("byte 0:", buf1[0]);

const buf2 = Buffer.from([72, 105, 33]); // "Hi!"
console.log("Buffer.from([72, 105, 33]):", buf2.toString());

