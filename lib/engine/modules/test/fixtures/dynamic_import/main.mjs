// Dynamic import — synchronous fallback (no Promises yet)
var mod = import('./helper.mjs');
export var greeting = mod.greet("world");
export var ver = mod.version;
