// Test timeouts with arrow functions
console.log('PID:', process.pid);
console.log('Setting up...');

setTimeout(() => {
  console.log('First timeout fired');
}, 100);

setTimeout(() => {
  console.log('Second timeout fired');
}, 500);

console.log('Timeouts set');





