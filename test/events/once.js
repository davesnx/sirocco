const emitter = EventEmitter();

emitter.once('oneshot', (val) => {
    console.log("Oneshot received:", val);
});

console.log("First emit:");
emitter.emit('oneshot', 'First');
console.log("Second emit (should not trigger):");
emitter.emit('oneshot', 'Second');

