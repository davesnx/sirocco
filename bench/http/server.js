// Simple HTTP server test
const server = http.createServer((req, res) => {
  console.log('Request:', req.method, req.url);
  console.log('Headers:', JSON.stringify(req.headers));

  res.setHeader('Content-Type', 'text/plain');
  res.writeHead(200);
  res.end('Hello from Sirocco HTTP server!\n');
});

server.listen(8080, '127.0.0.1', () => {
  console.log('HTTP server listening on http://127.0.0.1:8080');

  // Make a test request after server is ready
  setTimeout(() => {
    const client = net.connect(8080, '127.0.0.1', () => {
      console.log('Client connected, sending HTTP request...');
      client.write('GET /test HTTP/1.1\r\n');
      client.write('Host: localhost\r\n');
      client.write('Connection: close\r\n');
      client.write('\r\n');
    });

    client.on('data', (data) => {
      console.log('Response received:');
      console.log(data);
    });

    client.on('close', () => {
      console.log('Client connection closed');
      server.close(() => {
        console.log('Server closed');
      });
    });

    client.on('error', (err) => {
      console.log('Client error:', err.message);
    });
  }, 100);
});


