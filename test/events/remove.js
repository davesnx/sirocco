const emitter = EventEmitter();

const handler = (x) => console.log("Handler called with:", x);
emitter.on('test', handler);
console.log("Before remove - listenerCount:", emitter.listenerCount('test'));
emitter.emit('test', 'before');

emitter.off('test', handler);
console.log("After remove - listenerCount:", emitter.listenerCount('test'));
emitter.emit('test', 'after - should not print');

