// Thin Web Worker bindings: strings go in and out, one call each.
// on the page (a page opened from a file may not start workers: null then)
export const spawnImpl = url => () => { try { return new Worker(url); } catch (e) { return null; } };
// send a text to a worker, and take what it sends back
export const post = w => msg => () => { w.postMessage(msg); };
export const onMessage = w => f => () => { w.onmessage = e => f(e.data)(); };
// (the browser would also write the error to its console: that is prevented)
export const onError = w => f => () => { w.onerror = e => { e.preventDefault(); f(); }; };
// stop it, whatever it is doing
export const terminate = w => () => { w.terminate(); };
// how many logical processors the browser reports (1 when it will not say)
export const cores = () => (typeof navigator !== 'undefined' && navigator.hardwareConcurrency) || 1;
// inside a worker
// (the other end: take what the page sends, and answer)
export const onRequest = f => () => { self.onmessage = e => f(e.data)(); };
export const reply = msg => () => { self.postMessage(msg); };
// a list of records as text, to pass between a worker and the page
export const pack = xs => JSON.stringify(xs, (k, v) => typeof v === "number" ? Math.round(v * 10000) / 10000 : v);
export const unpack = text => { try { return JSON.parse(text); } catch (e) { return []; } };
