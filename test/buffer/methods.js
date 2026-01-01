const buf1 = Buffer.from("Hello");
console.log("Buffer.isBuffer(buf):", Buffer.isBuffer(buf1));
console.log("Buffer.isBuffer('string'):", Buffer.isBuffer("string"));

const buf2 = Buffer.alloc(10);
buf2.write("Hi!");
console.log("After write('Hi!'):", buf2.slice(0, 3).toString());

const buf3 = Buffer.from("Hello");
const buf4 = Buffer.alloc(10);
buf3.copy(buf4);
console.log("After copy:", buf4.slice(0, 5).toString());

const buf5 = Buffer.from("Hello");
const buf6 = Buffer.from("Hello");
const buf7 = Buffer.from("World");
console.log("equals same:", buf5.equals(buf6));
console.log("equals different:", buf5.equals(buf7));

console.log("Buffer.byteLength('Hello'):", Buffer.byteLength("Hello"));

