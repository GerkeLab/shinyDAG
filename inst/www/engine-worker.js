// Runs the TeX engine off the main thread. The engine keeps module-level state,
// so it compiles one picture at a time; the page kills and replaces this worker
// if TeX hangs.

let engine = null;
let loader = null;

async function load(config) {
  if (engine) return;
  const module = await import(config.entry);
  const resources = new module.BrowserResourceLoader(config.tex);
  await resources.preload();
  engine = module;
  loader = resources;
}

// A missing font throws inside one of the engine's timers, where nothing can
// catch it. The picture would otherwise wait forever.
self.addEventListener("unhandledrejection", (event) => {
  const reason = event.reason;
  self.postMessage({ fatal: true, message: String((reason && reason.message) || reason) });
});

self.onmessage = async (event) => {
  const { id, source, options, config } = event.data;
  const lines = [];
  const log = console.log;
  // With showConsole the engine prints the TeX log through console.log.
  console.log = (...args) => lines.push(args.join(" "));
  try {
    await load(config);
    const dvi = await engine.tex(source, { ...options, showConsole: true }, loader);
    const svg = await engine.dvi2svg(dvi, { disableSanitize: true });
    self.postMessage({ id, ok: true, svg });
  } catch (error) {
    self.postMessage({
      id,
      ok: false,
      stage: engine ? "tex" : "load",
      message: String((error && error.message) || error),
      log: lines.join("\n"),
    });
  } finally {
    console.log = log;
  }
};
