let register_all ctx =
  Console.register ctx;
  Process.register ctx;
  Timers.register ctx;
  Fs.register ctx;
  Path.register ctx;
  Url.register ctx;
  Events.register ctx;
  Encoding.register ctx;
  Buffer.register ctx
