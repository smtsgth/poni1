// Thin Web Worker bindings: strings go in and out, one call each.
export const spawnImpl = url => () => { try { return new Worker(url); } catch (e) { return null; } };
export const post = w => msg => () => { w.postMessage(msg); };
export const onMessage = w => f => () => { w.onmessage = e => f(e.data)(); };
export const onError = w => f => () => { w.onerror = e => { e.preventDefault(); f(); }; };
export const terminate = w => () => { w.terminate(); };
// inside a worker
export const onRequest = f => () => { self.onmessage = e => f(e.data)(); };
export const reply = msg => () => { self.postMessage(msg); };
// how many logical processors the browser reports (1 when it will not say)
export const cores = () => (typeof navigator !== 'undefined' && navigator.hardwareConcurrency) || 1;
