// Test process.kill
console.log('PID:', process.pid);

process.on('SIGUSR1', function() {
  console.log('Received SIGUSR1!');
});

// Send signal to self
setTimeout(function() {
  console.log('Sending SIGUSR1 to self...');
  process.kill(process.pid, 'SIGUSR1');
}, 100);

setTimeout(function() {
  console.log('Done');
}, 500);





