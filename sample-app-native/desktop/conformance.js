// Lynxtron main process for the conformance card (../LynxtronConformance.hs).
//
// The card calls every function of Miso.Native.Lynxtron against this host and
// reports each outcome with a "probe" message. This process prints them and
// exits 0 if every expected probe passed and Lynx reported no error, 1
// otherwise (or after a timeout).
//
//   npm run conformance
//   MISO_BUNDLE=/path/to/main.lynx.bundle npm run conformance
'use strict';
// `lynxtron` is built into the runtime, as `electron` is in Electron.
const { app, LynxWindow, lynxBridge } = require('lynxtron');
const fs = require('node:fs');
const path = require('node:path');

const bundle = process.env.MISO_BUNDLE || path.resolve(__dirname, '../../result/main.lynx.bundle');
// Lynxtron cannot open a window on Linux; CONFORMANCE_WINDOWLESS overrides.
const windowless = process.env.CONFORMANCE_WINDOWLESS
  ? process.env.CONFORMANCE_WINDOWLESS === '1'
  : process.platform === 'linux';
const TIMEOUT_MS = Number(process.env.CONFORMANCE_TIMEOUT_MS || 60000);

const expected = [
  'isLynxtron',
  'invokeNode',
  'invokeNode (Promise)',
  'invokeNodeTimeout (reply)',
  'invokeNodeTimeout (long limit)',
  'invokeNodeTimeout (no handler)',
  'invokeNodeTimeout (handler throws)',
  'callNativeModuleWith (no module)',
  'callNativeModuleWith (no method)',
  'callExposed',
  'callExposed (Promise)',
  'callExposed (nested)',
  'callExposed (not exposed)',
  'callExposed (rejected Promise)',
  'callExposed (function throws)',
  'callExposed (not a function)',
  'getExposed',
  'callExposedRaw (callback)',
  'callExposedRaw (returned object)',
  'nodeEventSub',
  'nodeEventSubArgs',
];

const results = new Map();
let errors = 0;
let ignored = 0;
let win = null;
let finished = false;

function finish(reason) {
  if (finished) return;
  finished = true;
  const failed = expected.filter((name) => results.get(name) !== true);
  if (reason) console.log(`conformance: ${reason}`);
  for (const name of failed) {
    console.log(`conformance: ${results.has(name) ? 'failed' : 'never reported'}: ${name}`);
  }
  console.log(`conformance: ${expected.length - failed.length}/${expected.length} probes passed`
    + `, ${errors} Lynx errors, ${ignored} console.error ignored`
    + ` (${process.platform}-${process.arch}, node ${process.versions.node})`);
  app.exit(failed.length === 0 && errors === 0 ? 0 : 1);
}

// card -> node, request/reply: Haskell `invokeNode`.
lynxBridge.handle('echo', (_event, args) => args);
lynxBridge.handle('later', () => new Promise((resolve) => setTimeout(() => resolve('later'), 50)));
lynxBridge.handle('throws', () => { throw new Error('handler threw (the test expects this)'); });
// The throwing handler above rejects inside the runtime; that is the point.
process.on('unhandledRejection', () => {});

// card -> node, fire-and-forget: Haskell `sendNode`.
lynxBridge.on('probe', ({ name, ok, detail }) => {
  console.log(`conformance: ${ok ? 'pass' : 'FAIL'}  ${name}${detail ? `  [${detail}]` : ''}`);
  results.set(name, ok === true);
  if (expected.every((probe) => results.has(probe))) finish();
});

// node -> card, global events: Haskell `nodeEventSub` and `nodeEventSubArgs`.
// Sent once the card says its probes have run, and again shortly after in
// case its subscriptions were not listening yet.
lynxBridge.on('ready', () => {
  const send = () => {
    if (!win || win.isDestroyed()) return;
    win.sendGlobalEvent('ping', 7, 'the first argument is the payload');
    win.sendGlobalEvent('pair', 7, 'seven');
  };
  setTimeout(send, 200);
  setTimeout(send, 1500);
});

app.whenReady().then(() => {
  if (!fs.existsSync(bundle)) {
    console.error(`conformance: no bundle at ${bundle}`);
    app.exit(1);
    return;
  }
  win = new LynxWindow({
    width: 520,
    height: 720,
    title: 'miso × Lynxtron conformance',
    windowless,
    lynxPreference: { preload: path.join(__dirname, 'conformance-preload.js') },
  });
  // Lynx reports uncaught JavaScript exceptions here (the event is not
  // documented; Lynxtron's own specs use it). Under MicroHs one of those stops
  // the Haskell runtime of the thread it happens on, and the probes cannot
  // stand in for this: they run on the background thread and all pass while
  // the main thread's runtime is dead. It is not a complete net: a GHC-JS
  // thread killed by a JavaScript exception and an uncaught Haskell exception
  // are not reported. console.error arrives the same way and is not a failure;
  // counting it shows the event is wired up (the GHC-JS bundle logs one).
  win.on('receive-lynx-window-error', (_event, _type, code, message) => {
    let text = String(message);
    try { text = String(JSON.parse(text).rawError.message); } catch {}
    if (text.startsWith('console.error:')) { ignored += 1; return; }
    errors += 1;
    console.log(`conformance: Lynx error ${code}: ${text}`);
  });
  win.loadFile(bundle);
  if (!windowless) win.show();
  setTimeout(() => finish(`timed out after ${TIMEOUT_MS} ms`), TIMEOUT_MS);
});
app.on('window-all-closed', () => {});
