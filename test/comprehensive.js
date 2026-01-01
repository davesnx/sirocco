const _fs = typeof require !== 'undefined' ? require('fs') : globalThis.fs;
const _writeFileSync = _fs ? _fs.writeFileSync : writeFileSync;
const _readFile = _fs ? _fs.readFile : readFile;

console.log("Platform:", process.platform);
console.log("Version:", process.version);
console.log("CWD:", process.cwd());

const testData = "Hello from JS Runtime!";
_writeFileSync("test/data.txt", testData);
console.log("\nWrote data.txt");

console.log("\nStarting async operations...");

setTimeout(() => {
    console.log("\n[After 100ms] Reading file asynchronously...");
    _readFile("test/data.txt", (err, content) => {
        if (err) {
            console.error("Error:", err);
            process.exit(1);
        }
        console.log("File content:", content.toString ? content.toString() : content);
    });
}, 100);

let ticks = 0;
const ticker = setInterval(() => {
    ticks++;
    console.log("Tick", ticks);
    if (ticks >= 3) {
        clearInterval(ticker);
        console.log("\nAll operations complete!");
    }
}, 50);

console.log("Event loop running...");

