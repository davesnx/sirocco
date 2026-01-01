readFile("test/hello.js", (err, data) => {
    if (err) {
        console.error("Error reading file:", err);
    } else {
        console.log("Async read complete, got", data.length, "characters");
    }
});

