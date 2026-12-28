// Thin Web Audio bindings: each one is a single call on the browser API.
// (`webkitAudioContext` is what older Safari calls it.) What each does is in WebAudio.purs.
// ---- the engine: made, woken, put to sleep; its clock, its rate and its way out ----
export const newContext = () => new (window.AudioContext || window.webkitAudioContext)();
export const resumeCtx = ac => () => { ac.resume(); };
export const suspendCtx = ac => () => { ac.suspend(); };
export const currentTime = ac => () => ac.currentTime;
export const sampleRate = ac => ac.sampleRate;
export const destination = ac => ac.destination;
// ---- new nodes: volume, tone, recorded sound, filter, compressor, left and right ----
export const createGain = ac => () => ac.createGain();
export const createOscillator = ac => () => ac.createOscillator();
export const createBufferSource = ac => () => ac.createBufferSource();
export const createBiquadFilter = ac => () => ac.createBiquadFilter();
export const createCompressor = ac => () => ac.createDynamicsCompressor();
export const createPanner = ac => () => ac.createStereoPanner();
// ---- a node's knobs: `param` finds one by name, the others set it, now, at a time, or gliding ----
export const param = name => node => node[name];
export const setValue = p => v => () => { p.value = v; };
export const setValueAtTime = p => v => t => () => { p.setValueAtTime(v, t); };
export const linearRamp = p => v => t => () => { p.linearRampToValueAtTime(v, t); };
export const expRamp = p => v => t => () => { p.exponentialRampToValueAtTime(v, t); };
// ---- wiring the nodes up, and starting and stopping them at a time of the clock ----
export const connect = a => b => () => { a.connect(b); };
export const setType = node => ty => () => { node.type = ty; };
export const setBuffer = src => buf => () => { src.buffer = buf; };
export const start = node => t => () => { node.start(t); };
export const stop = node => t => () => { node.stop(t); };
// one channel, at the rate the engine works with
export const createBuffer = ac => len => () => ac.createBuffer(1, len, ac.sampleRate);
export const copyToChannel = buf => data => () => { buf.copyToChannel(data, 0); };
// a recorded sound (a compressed file's bytes) as numbers; the answer comes later, as a promise
export const decodeAudioData = ac => bytes => () => ac.decodeAudioData(bytes);
