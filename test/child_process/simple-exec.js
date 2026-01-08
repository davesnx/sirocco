// Simplified test - just call exec without any async
console.log('Testing simple exec...');
console.log('About to call exec');
child_process.exec('echo hello', (err, stdout, stderr) => {
  console.log('Callback received');
  console.log('stdout:', stdout);
});
console.log('After exec call');


