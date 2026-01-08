// Test SIGINT handling
console.log('PID:', process.pid);
console.log('Waiting for SIGINT (Ctrl+C)...');

process.on('SIGINT', function() {
  console.log('Received SIGINT!');
  console.log('Exiting gracefully...');
  process.exit(0);
});

// Keep the process alive
let count = 0;
const interval = setInterval(function() {
  count++;
  console.log('Tick', count);
  if (count >= 10) {
    console.log('Timeout - no SIGINT received');
    clearInterval(interval);
  }
}, 500);

console.log('Signal handler registered');





