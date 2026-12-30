import { counter, increment } from './counter.mjs';

// counter starts at 0
export var before = counter;

// Call increment — this should mutate the exporter's counter
increment();

// Live binding: we should see the updated value
export var after = counter;
