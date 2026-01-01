const emitter = EventEmitter();

emitter.on('data', (msg) => {
    console.log("Received data:", msg);
});

emitter.on('data', (msg) => {
    console.log("Second listener got:", msg);
});

console.log("Emitting 'data' event:");
emitter.emit('data', 'Hello World');

