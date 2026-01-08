const iterations = 8193;
let completed = 0;
const start = Date.now();
for (let i = 0; i < iterations; i++) {
    const result = setTimeout(() => {
        completed++;
        if (completed === iterations) {
            const elapsed = Date.now() - start;
            console.log('Completed ' + iterations + ' timers in ' + elapsed + 'ms');
        }
    }, 0);
    if (result === -1 || result === undefined) {
        console.log('Timer ' + i + ' failed to schedule!');
    }
}
console.log('Scheduled ' + iterations + ' timers, waiting...');
