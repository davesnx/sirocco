fs.promises.readFile("test/hello.js")
  .then((content) => {
    console.log("Read", content.length, "characters");
    console.log("First 50 chars:", content.substring(0, 50));
  })
  .catch((err) => {
    console.error("Error:", err.message);
  });

