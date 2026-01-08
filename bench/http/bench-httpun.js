// Minimal HTTP server for benchmarking - httpun version
const server = http.createServer((req, res) => {
  res.writeHead(200);
  res.end('OK');
});

server.listen(3000, '127.0.0.1', () => {
  console.log('httpun server ready on port 3000');
});

