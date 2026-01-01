const emitter = EventEmitter();

emitter.on('cleanup1', () => console.log("cleanup1"));
emitter.on('cleanup2', () => console.log("cleanup2"));
console.log("Events before:", emitter.eventNames());
emitter.removeAllListeners('cleanup1');
console.log("After removing cleanup1:", emitter.eventNames());
emitter.removeAllListeners();
console.log("After removing all:", emitter.eventNames());

