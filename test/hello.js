console.log("Hello from Sirocco!");
console.log("Platform:", process.platform);
console.log("Version:", process.version);
console.log("CWD:", process.cwd());
console.log("Arguments:", process.argv);

const sum = (a, b) => a + b;
console.log("2 + 3 =", sum(2, 3));

const person = {
    name: "Sirocco",
    type: "JavaScript Runtime"
};
console.log("Runtime name:", person.name);

