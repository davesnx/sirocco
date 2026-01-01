fs.promises.readFile("nonexistent-file.txt")
  .then((content) => {
    console.log("This won't print");
  })
  .catch((err) => {
    console.log("Caught error:", err.code, "-", err.message);
  });

