fs.promises.writeFile("test/promise-test.txt", "Hello from Promises!")
  .then(() => {
    console.log("File written successfully");
    return fs.promises.readFile("test/promise-test.txt");
  })
  .then((content) => {
    console.log("Read back:", content);
    return fs.promises.unlink("test/promise-test.txt");
  })
  .then(() => {
    console.log("Cleanup complete");
  })
  .catch((err) => {
    console.error("Chain error:", err.message);
  });

