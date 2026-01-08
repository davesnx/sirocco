console.log("Starting...");
let count = 0;
setTimeout(() => {
    count++;
    console.log("Timer 1 fired, count:", count);
}, 0);
setTimeout(() => {
    count++;
    console.log("Timer 2 fired, count:", count);
}, 0);
console.log("Timers scheduled");

