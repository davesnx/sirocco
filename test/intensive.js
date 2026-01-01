const iterations = 500000;

let total = 0;

function fib(n) {
    if (n <= 1) return n;
    return fib(n - 1) + fib(n - 2);
}

const start = Date.now();

for (let round = 0; round < 5; round++) {
    total += fib(30);

    const arr = new Array(iterations);
    for (let i = 0; i < iterations; i++) {
        arr[i] = Math.sqrt(i) + Math.sin(i);
    }
    let sum = 0;
    for (let i = 0; i < arr.length; i++) {
        sum += arr[i];
    }
    total += sum;

    const obj = {};
    for (let i = 0; i < 50000; i++) {
        obj["k" + i] = i * 2;
    }
    for (let i = 0; i < 50000; i++) {
        total += obj["k" + i];
    }

    const data = { values: [], meta: { round } };
    for (let i = 0; i < 1000; i++) {
        data.values.push({ id: i, val: Math.random() });
    }
    for (let i = 0; i < 100; i++) {
        const s = JSON.stringify(data);
        const p = JSON.parse(s);
        total += p.values.length;
    }
}

const elapsed = Date.now() - start;
console.log(`Total: ${total}`);
console.log(`Time: ${elapsed}ms`);
console.log("Done.");

