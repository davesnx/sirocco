fs.mkdirSync('./test-dir');
console.log("Created test-dir, exists:", fs.existsSync('./test-dir'));
fs.rmdirSync('./test-dir');
console.log("Removed test-dir, exists:", fs.existsSync('./test-dir'));

