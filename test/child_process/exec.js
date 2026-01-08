// Test child_process.exec
console.log('Testing child_process.exec...');

child_process.exec('echo "Hello from exec" && echo "stderr test" >&2', (err, stdout, stderr) => {
  if (err) {
    console.log('Error:', err.message);
  }
  console.log('stdout:', stdout.trim());
  console.log('stderr:', stderr.trim());
  console.log('Test completed!');
});

console.log('exec called, waiting for completion...');


