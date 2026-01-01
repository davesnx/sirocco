const _fs = typeof require !== 'undefined' ? require('fs') : (typeof fs !== 'undefined' ? fs : globalThis.fs);
const _writeFileSync = _fs ? _fs.writeFileSync : writeFileSync;
const _readFileSync = _fs ? _fs.readFileSync : readFileSync;
const _statSync = _fs ? _fs.statSync : statSync;
const _unlinkSync = _fs ? _fs.unlinkSync : unlinkSync;

const iterations = 1000;
const testData = "Hello World! This is test data for the benchmark.\n".repeat(100);

console.log("=== File I/O Benchmark ===");

const start = Date.now();

for (let i = 0; i < iterations; i++) {
    const path = `/tmp/sirocco_bench_${i}.txt`;
    _writeFileSync(path, testData);
}
console.log(`Wrote ${iterations} files: ${Date.now() - start}ms`);

const readStart = Date.now();
for (let i = 0; i < iterations; i++) {
    const path = `/tmp/sirocco_bench_${i}.txt`;
    const content = _readFileSync(path, "utf8");
}
console.log(`Read ${iterations} files: ${Date.now() - readStart}ms`);

const statStart = Date.now();
for (let i = 0; i < iterations; i++) {
    const path = `/tmp/sirocco_bench_${i}.txt`;
    const stat = _statSync(path);
}
console.log(`Stat ${iterations} files: ${Date.now() - statStart}ms`);

const cleanStart = Date.now();
for (let i = 0; i < iterations; i++) {
    const path = `/tmp/sirocco_bench_${i}.txt`;
    _unlinkSync(path);
}
console.log(`Cleanup ${iterations} files: ${Date.now() - cleanStart}ms`);

const total = Date.now() - start;
console.log(`\nTotal: ${total}ms`);
console.log("Done.");

