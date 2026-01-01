fs.writeFileSync('./test-rename.txt', 'Hello');
fs.renameSync('./test-rename.txt', './test-renamed.txt');
console.log("Exists original:", fs.existsSync('./test-rename.txt'));
console.log("Exists new:", fs.existsSync('./test-renamed.txt'));
fs.unlinkSync('./test-renamed.txt');

