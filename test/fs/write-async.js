writeFile("test/async-output.txt", "Async write test!", (err) => {
    if (err) {
        console.error("Error writing file:", err);
    } else {
        console.log("Async write complete!");
        readFile("test/async-output.txt", (err2, data) => {
            if (err2) {
                console.error("Error reading back:", err2);
            } else {
                console.log("Read back:", data);
            }
        });
    }
});

