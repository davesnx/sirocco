const iterations = 1000000;

console.log("=== Compute Benchmark ===");

function fib(n) {
    if (n <= 1) return n;
    return fib(n - 1) + fib(n - 2);
}

let start = Date.now();
const fibResult = fib(35);
console.log(`Fibonacci(35) = ${fibResult}: ${Date.now() - start}ms`);

start = Date.now();
const arr = [];
for (let i = 0; i < iterations; i++) {
    arr.push(i);
}
let sum = 0;
for (let i = 0; i < arr.length; i++) {
    sum += arr[i];
}
console.log(`Array sum (${iterations} items): ${Date.now() - start}ms`);

start = Date.now();
const obj = {};
for (let i = 0; i < iterations / 10; i++) {
    obj["key" + i] = i;
}
let objSum = 0;
for (let i = 0; i < iterations / 10; i++) {
    objSum += obj["key" + i];
}
console.log(`Object operations (${iterations / 10} items): ${Date.now() - start}ms`);

start = Date.now();
let str = "";
for (let i = 0; i < 10000; i++) {
    str += "x";
}
console.log(`String concat (10000 chars): ${Date.now() - start}ms`);

start = Date.now();
let mathResult = 0;
for (let i = 0; i < iterations; i++) {
    mathResult += Math.sqrt(i) * Math.sin(i) + Math.cos(i);
}
console.log(`Math operations (${iterations} items): ${Date.now() - start}ms`);

start = Date.now();
const jsonObj = { name: "test", values: [1, 2, 3, 4, 5], nested: { a: 1, b: 2 } };
for (let i = 0; i < 100000; i++) {
    const s = JSON.stringify(jsonObj);
    JSON.parse(s);
}
console.log(`JSON ops (100000 iterations): ${Date.now() - start}ms`);

