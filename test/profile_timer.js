// Profile timer-heavy workload
const iterations = 100;
let completed = 0;

console.log(`Scheduling ${iterations} timers...`);
const start = Date.now();

for (let i = 0; i < iterations; i++) {
    setTimeout(() => {
        completed++;
        if (completed === iterations) {
            const elapsed = Date.now() - start;
            console.log(`Completed ${iterations} timers in ${elapsed}ms`);
            console.log(`Avg: ${(elapsed / iterations).toFixed(3)}ms per timer`);
        }
    }, 0);
}
console.log("All timers scheduled");
