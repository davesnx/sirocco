Test setTimeout/setInterval/clearTimeout/clearInterval
  $ sirocco async.js
  All timers scheduled, entering event loop...
  Interval tick: 1
  Timeout 1: fired after 100ms
  Timeout 3: starting nested timeout
  Interval tick: 2
  Timeout 2: fired after 200ms
  Timeout 3.1: nested timeout fired!
  Interval tick: 3
  Clearing interval after 3 ticks
