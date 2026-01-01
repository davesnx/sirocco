fs.writeFileSync('./test-file.txt', 'Hello from sirocco!');
fs.copyFileSync('./test-file.txt', './test-file-copy.txt');
console.log("Copied file, content:", fs.readFileSync('./test-file-copy.txt'));
fs.unlinkSync('./test-file.txt');
fs.unlinkSync('./test-file-copy.txt');

