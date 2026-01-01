writeFileSync("test/test-output.txt", "Hello from Sirocco!");
console.log("Wrote test-output.txt");
const written = readFileSync("test/test-output.txt");
console.log("Verified content:", written);

