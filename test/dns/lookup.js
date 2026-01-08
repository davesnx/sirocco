// Test DNS lookup
console.log('Testing DNS lookup...');

dns.lookup('localhost', (err, address, family) => {
  if (err) {
    console.log('Error:', err.message);
  } else {
    console.log('localhost resolved to:', address, '(IPv' + family + ')');
  }
});

dns.lookup('127.0.0.1', (err, address, family) => {
  if (err) {
    console.log('Error:', err.message);
  } else {
    console.log('127.0.0.1 resolved to:', address, '(IPv' + family + ')');
  }
});

// Test resolve
dns.resolve('localhost', (err, addresses) => {
  if (err) {
    console.log('Resolve error:', err.message);
  } else {
    console.log('localhost addresses:', addresses);
  }
});

console.log('DNS tests queued');





