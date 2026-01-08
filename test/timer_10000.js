const iterations = 10000;
let completed = 0;
const start = Date.now();
for (let i = 0; i < iterations; i++) {
    setTimeout(() => {
        completed++;
        if (completed === iterations) {
            const elapsed = Date.now() - start;
            console.log('Completed ' + iterations + ' timers in ' + elapsed + 'ms');
        }
    }, 0);
}
