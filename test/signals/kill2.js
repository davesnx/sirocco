// Test process.kill with debug
console.log('PID:', process.pid);
console.log('Setting up...');

let done1 = false;
let done2 = false;

setTimeout(function() {
  console.log('First timeout fired');
  done1 = true;
}, 100);

setTimeout(function() {
  console.log('Second timeout fired');
  done2 = true;
}, 500);

console.log('Timeouts set');





