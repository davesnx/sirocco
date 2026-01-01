async function demonstrateAsyncAwait() {
  try {
    const content = await fs.promises.readFile("test/data.txt");
    console.log("Async read:", content.length, "chars");

    const stats = await fs.promises.stat("test/data.txt");
    console.log("Is file:", stats.isFile());
    console.log("Is directory:", stats.isDirectory());

    await fs.promises.mkdir("test/temp-dir");
    console.log("Created temp-dir");

    const entries = await fs.promises.readdir("test");
    console.log("Directory has", entries.length, "entries");

    await fs.promises.rmdir("test/temp-dir");
    console.log("Removed temp-dir");

  } catch (err) {
    console.error("Async error:", err.message);
  }
}

demonstrateAsyncAwait();

