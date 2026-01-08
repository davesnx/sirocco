// Test thread pool with fs operation
console.log('Testing thread pool...');

fs.readFile('./test/hello.js', function(err, data) {
  if (err) {
    console.log('Error:', err.message);
  } else {
    console.log('File read OK, length:', data.length);
  }
  console.log('Done');
});

console.log('Read queued');





