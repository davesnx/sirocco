const stat = fs.statSync('test/hello.js');
console.log("size:", stat.size);
console.log("isFile():", stat.isFile());
console.log("isDirectory():", stat.isDirectory());

