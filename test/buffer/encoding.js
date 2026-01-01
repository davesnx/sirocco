const hexBuf = Buffer.from("48656c6c6f", "hex");
console.log("Buffer.from hex:", hexBuf.toString());

const base64Buf = Buffer.from("SGVsbG8=", "base64");
console.log("Buffer.from base64:", base64Buf.toString());

const testBuf = Buffer.from("Hello");
console.log("toString hex:", testBuf.toString('hex'));
console.log("toString base64:", testBuf.toString('base64'));

