setTimeout(() => {
    console.log("Timeout 1: fired after 100ms");
}, 100);

setTimeout(() => {
    console.log("Timeout 2: fired after 200ms");
}, 200);

setTimeout(() => {
    console.log("Timeout 3: starting nested timeout");
    setTimeout(() => {
        console.log("Timeout 3.1: nested timeout fired!");
    }, 50);
}, 150);

const cancelMe = setTimeout(() => {
    console.log("This should not print - it was cancelled");
}, 300);
clearTimeout(cancelMe);

let count = 0;
const intervalId = setInterval(() => {
    count++;
    console.log("Interval tick:", count);
    if (count >= 3) {
        console.log("Clearing interval after 3 ticks");
        clearInterval(intervalId);
    }
}, 80);

console.log("All timers scheduled, entering event loop...");

