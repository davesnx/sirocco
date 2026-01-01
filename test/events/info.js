const emitter = EventEmitter();

emitter.on('data', () => {});
emitter.on('data', () => {});
emitter.on('other', () => {});

console.log("listenerCount('data'):", emitter.listenerCount('data'));
console.log("eventNames():", emitter.eventNames());

