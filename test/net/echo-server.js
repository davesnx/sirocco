// Simple echo server test
const server = net.createServer((socket) => {
  console.log('Client connected');

  socket.on('data', (data) => {
    console.log('Received:', data);
    socket.write('Echo: ' + data);
  });

  socket.on('close', () => {
    console.log('Client disconnected');
  });

  socket.on('error', (err) => {
    console.log('Socket error:', err.message);
  });
});

server.listen(9999, '127.0.0.1', () => {
  console.log('Echo server listening on port 9999');

  // Connect a client after server is ready
  setTimeout(() => {
    const client = net.connect(9999, '127.0.0.1', () => {
      console.log('Client connected to server');
      client.write('Hello, World!');
    });

    client.on('data', (data) => {
      console.log('Client received:', data);
      client.end();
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





