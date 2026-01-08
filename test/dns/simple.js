// Simple DNS test
console.log('Testing simple DNS...');

// Just test callback-based lookup
dns.lookup('localhost', function(err, address, family) {
  if (err) {
    console.log('Error:', err.message);
  } else {
    console.log('Result:', address, family);
  }
  console.log('Done');
});

console.log('Lookup queued');





