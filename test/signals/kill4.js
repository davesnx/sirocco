// Test timeouts with interval
console.log('Setting up...');

setTimeout(() => {
  console.log('First timeout fired');
}, 100);

setTimeout(() => {
  console.log('Second timeout fired');
}, 500);

let count = 0;
const interval = setInterval(() => {
  count++;
  console.log('Tick', count);
  if (count >= 3) {
    clearInterval(interval);
  }
}, 200);

console.log('Timeouts set');





