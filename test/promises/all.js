Promise.all([
  fs.promises.stat("test/hello.js"),
  fs.promises.stat("test/async.js"),
  fs.promises.stat("test/compute.js")
]).then((results) => {
  console.log("Got stats for 3 files:");
  results.forEach((stat, i) => {
    console.log("  File", i + 1, "- size:", stat.size, "bytes");
  });
}).catch((err) => {
  console.error("Promise.all error:", err.message);
});

