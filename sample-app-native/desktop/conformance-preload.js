// Preload for the conformance card (../LynxtronConformance.hs). Runs in the
// card's background thread with Node access; everything here appears to the
// card as NativeModules.nodejs.exposed.<name>.
'use strict';
// Built into the runtime, so the test needs no node_modules of its own.
const { contextBridge } = require('lynxtron');

contextBridge.exposeInLynxBTS({
  version: 42,
  add: (a, b) => a + b,
  greet: async (who) => `hello, ${who}`,
  text: { upper: (s) => s.toUpperCase() },
  rejects: () => Promise.reject(new Error('rejected (the test expects this)')),
  throws: () => { throw new Error('threw (the test expects this)'); },
  applyTo: (value, f) => f(value),
  createCounter: (start) => { let n = start; return { next: () => ++n }; },
});
