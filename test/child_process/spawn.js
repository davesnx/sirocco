// Test child_process.spawn
console.log('Testing child_process.spawn...');

const child = child_process.spawn('echo', ['Hello', 'from', 'child']);

child.stdout.on('data', (data) => {
  console.log('stdout:', data.trim());
});

child.stderr.on('data', (data) => {
  console.log('stderr:', data.trim());
});

child.on('exit', (code, signal) => {
  console.log('Child exited with code:', code, 'signal:', signal);
});

child.on('close', (code, signal) => {
  console.log('Child closed with code:', code, 'signal:', signal);
  console.log('Test completed!');
});

console.log('Child PID:', child.pid);


