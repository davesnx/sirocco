const iterations = 100000;

console.log("Benchmark 1: Try/catch (no throw)");
let start = Date.now();
let sum = 0;
for (let i = 0; i < iterations; i++) {
    try {
        sum += i;
    } catch (e) {
    }
}
console.log(`  ${iterations} iterations: ${Date.now() - start}ms`);

console.log("Benchmark 2: Throw and catch");
start = Date.now();
let caught = 0;
for (let i = 0; i < iterations / 10; i++) {
    try {
        throw new Error("test");
    } catch (e) {
        caught++;
    }
}
console.log(`  ${iterations / 10} iterations: ${Date.now() - start}ms`);

console.log("Benchmark 3: Error creation only");
start = Date.now();
for (let i = 0; i < iterations / 10; i++) {
    const err = new Error("test error " + i);
}
console.log(`  ${iterations / 10} iterations: ${Date.now() - start}ms`);

console.log("Benchmark 4: Nested try/catch");
start = Date.now();
for (let i = 0; i < iterations / 100; i++) {
    try {
        try {
            try {
                throw new Error("deep");
            } catch (e) {
                throw e;
            }
        } catch (e) {
            throw e;
        }
    } catch (e) {
    }
}
console.log(`  ${iterations / 100} iterations: ${Date.now() - start}ms`);

