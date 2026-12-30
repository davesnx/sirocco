import { run, bench, boxplot, summary, do_not_optimize } from 'mitata';

(async () => {
  summary(() => {
    bench('new Array($size)', function* (state) {
      const size = state.get('size');
      yield () => do_not_optimize(new Array(size));
    }).args('size', [10, 100, 1000]);

    bench('Array.from($size)', function* (state) {
      const size = state.get('size');
      yield () => do_not_optimize(Array.from({ length: size }));
    }).args('size', [10, 100, 1000]);
  });

  summary(() => {
    bench('Date.now()', () => do_not_optimize(Date.now()));
    bench('performance.now()', () => do_not_optimize(performance.now()));
  });

  summary(() => {
    bench('JSON.parse', () => do_not_optimize(JSON.parse('{"a":1,"b":2}')));
    bench('JSON.stringify', () => do_not_optimize(JSON.stringify({ a: 1, b: 2 })));
  });

  summary(() => {
    bench('string concat +', () => do_not_optimize('hello' + ' ' + 'world'));
    bench('template literal', () => do_not_optimize(`hello ${'world'}`));
  });

  await run();
})();
