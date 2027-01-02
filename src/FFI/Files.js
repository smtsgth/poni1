// Weight files: JSON and safetensors, read and written in the browser.
// --- network files: plain JSON, readable by other tools -------------------
// How the formats are named inside the files: one brain, and several. It is for people to read:
// a file is told by what is in it, so those with the names of earlier versions can be read too.
const ONE = "neural-weights", MANY = "neural-weights-list";
// Whether a value is a real number (a file from elsewhere may hold anything).
const finite = v => typeof v === "number" && isFinite(v);
// Whether it is a list of exactly n such numbers.
const numbers = (a, n) => Array.isArray(a) && a.length === n && a.every(finite);
// A brain as it is written in a file: weights of the first layer (all of one hidden unit's
// together), its offsets, weights of the output and its offset.
const plain = b => ({ format: ONE, version: 1, name: b.name, games: b.games, inputs: b.net.inp, hidden: b.net.hid, w1: b.net.w1, b1: b.net.b1, w2: b.net.w2, b2: b.net.b2 });
// The way back, with every size checked: null when it is not a brain. A missing name or number
// of games does no harm.
const tidy = o => {
  if (!o || typeof o !== "object") return null;
  const inp = o.inputs, hid = o.hidden;
  if (!Number.isInteger(inp) || !Number.isInteger(hid) || inp < 1 || hid < 1) return null;
  if (!numbers(o.w1, inp * hid) || !numbers(o.b1, hid) || !numbers(o.w2, hid) || !finite(o.b2)) return null;
  return { name: typeof o.name === "string" ? o.name : "", games: Number.isInteger(o.games) && o.games >= 0 ? o.games : 0, net: { inp, hid, w1: o.w1, b1: o.b1, w2: o.w2, b2: o.b2 } };
};
// indented, as people may open these files
export const brainJson = b => JSON.stringify(plain(b), null, 1);
export const brainsJson = bs => JSON.stringify({ format: MANY, version: 1, brains: bs.map(plain) }, null, 1);
// A file may hold one brain, several under "brains", or a bare list of them; those that cannot
// be read are left out. A file with more than `max` brains is refused whole (on import only).
export const parseBrains = (text, max = Infinity) => {
  try { return brainsIn(JSON.parse(text), max); } catch (e) { return []; }
};
// The brains in parsed JSON, as `parseBrains` reads them.
const brainsIn = (j, max) => {
  const list = Array.isArray(j) ? j : j && Array.isArray(j.brains) ? j.brains : [j];
  if (list.length > max) return [];
  return list.map(tidy).filter(x => x);
};
// A browser saves a file when a link with a `download` name is clicked, so make one and click it.
// The address of the data is given back a little later, once the saving has begun.
const saveFile = (name, blob) => {
  const a = document.createElement("a");
  a.href = URL.createObjectURL(blob);
  a.download = name;
  document.body.appendChild(a);
  a.click();
  a.remove();
  setTimeout(() => URL.revokeObjectURL(a.href), 1000);
};
// Save a text under a file name.
export const download = name => text => () => saveFile(name, new Blob([text], { type: "application/json" }));
// --- inside the app: the same safetensors, as base64 text, in exact 64-bit numbers ---
// Bytes as text. They go in pieces, as a function can be given only so many arguments at once.
const toBase64 = bytes => {
  let s = "";
  for (let i = 0; i < bytes.length; i += 0x8000) s += String.fromCharCode.apply(null, bytes.subarray(i, i + 0x8000));
  return btoa(s);
};
// And back.
const fromBase64 = text => Uint8Array.from(atob(text), c => c.charCodeAt(0));
// 64-bit numbers here, so that learning goes on from exactly where it stood.
export const brainBase64 = b => toBase64(safetensors([b], false, true));
export const parseBase64 = text => { try { return fromSafetensors(fromBase64(text).buffer); } catch (e) { return []; } };
// The same for the bytes of a safetensors file.
export const downloadBytes = name => bytes => () => saveFile(name, new Blob([bytes], { type: "application/octet-stream" }));
// --- safetensors: 8-byte header size, a JSON header, then raw little-endian numbers ---
const enc = new TextEncoder();
// The four tensors of a brain, their shapes and their numbers.
const parts = ["w1", "b1", "w2", "b2"];
const shapeOf = (b, p) => p === "w1" ? [b.net.hid, b.net.inp] : p === "b2" ? [1] : [b.net.hid];
const dataOf = (b, p) => p === "b2" ? [b.net.b2] : b.net[p];
// Write brains as one file. With `prefixed` the tensors of brain i are named "i.w1" and so on, as
// several must be told apart; `wide` writes 64-bit numbers instead of 32-bit ones. Names and
// games go into the metadata, which the format allows to be text only.
const safetensors = (bs, prefixed, wide) => {
  const width = wide ? 8 : 4;
  const header = { __metadata__: { format: prefixed ? MANY : ONE } };
  // First the header: where each tensor will lie, counted from the end of the header.
  let size = 0;
  const entries = [];
  bs.forEach((b, i) => {
    // what the names of this brain begin with
    const pre = prefixed ? i + "." : "";
    header.__metadata__[pre + "name"] = b.name;
    header.__metadata__[pre + "games"] = String(b.games);
    parts.forEach(p => {
      const data = dataOf(b, p);
      header[pre + p] = { dtype: wide ? "F64" : "F32", shape: shapeOf(b, p), data_offsets: [size, size + data.length * width] };
      // remember where its numbers go; the next tensor follows right after
      entries.push([size, data]);
      size += data.length * width;
    });
  });
  let json = JSON.stringify(header);
  json += " ".repeat((8 - json.length % 8) % 8); // keep the numbers aligned
  // Then the file: the length of the header, the header, the numbers.
  const head = enc.encode(json);
  const out = new Uint8Array(8 + head.length + size);
  const view = new DataView(out.buffer);
  // (`true`: the lowest byte first, as the format wants all its numbers)
  view.setBigUint64(0, BigInt(head.length), true);
  out.set(head, 8);
  // the numbers begin after those 8 bytes and the header
  const put = wide ? view.setFloat64 : view.setFloat32;
  const base = 8 + head.length;
  for (const [at, data] of entries) data.forEach((v, k) => put.call(view, base + at + k * width, v, true));
  return out;
};
// for files: 32-bit numbers make the smaller one, 64-bit ones (`wide`) lose nothing
export const brainBytes = wide => b => safetensors([b], false, wide);
export const brainsBytes = wide => bs => safetensors(bs, true, wide);
// The numbers of one tensor, or null if it is of another type than these two, its shape is not
// a list of whole positive sizes, its size does not fit its shape, its offsets are negative or
// reversed, or it would reach past the end of the file. `room` is how many more numbers the file may expand to, shared by all its tensors:
// a tensor that needs more than is left throws, which refuses the whole file. Ranges may share
// their bytes, so it is the room, not the ranges, that bounds how many numbers are made.
const readTensor = (view, base, t, room) => {
  const bytes = { F32: 4, F64: 8 }[t.dtype];
  const [from, to] = t.data_offsets || [];
  if (!bytes || !Number.isInteger(from) || !Number.isInteger(to)) return null;
  // an offset before the data, or an end before its start: this brain is skipped, the rest of the file is read
  if (from < 0 || to < from) return null;
  // how many numbers the shape asks for
  const shape = t.shape;
  if (shape.length === 0 || !shape.every(d => Number.isInteger(d) && d > 0)) return null;
  const count = shape.reduce((x, y) => x * y, 1);
  if (to - from !== bytes * count || base + to > view.byteLength) return null;
  // counted before any are made
  if (count > room.left) throw new RangeError("the file expands to too many numbers");
  room.left -= count;
  const out = [];
  for (let at = base + from; at < base + to; at += bytes) out.push(bytes === 4 ? view.getFloat32(at, true) : view.getFloat64(at, true));
  return out;
};
// Read such a file, wherever it comes from: every tensor whose name ends in "w1" begins a brain,
// and the text before that is its prefix. A file with more than `max` brains is refused whole.
// The numbers it may expand to are its length in bytes over four (see readTensor).
const fromSafetensors = (buffer, max = Infinity) => {
  try {
    const view = new DataView(buffer);
    // the length of the header; what is no such file mostly gives nonsense here
    const n = Number(view.getBigUint64(0, true));
    if (n < 2 || 8 + n > buffer.byteLength) return [];
    const header = JSON.parse(new TextDecoder().decode(new Uint8Array(buffer, 8, n)));
    const meta = header.__metadata__ || {};
    const base = 8 + n;
    const keys = Object.keys(header).filter(k => k.endsWith("w1") && k !== "__metadata__");
    if (keys.length > max) return [];
    // shared by all the brains of the file
    const room = { left: buffer.byteLength / 4 };
    return keys.map(k => {
      const pre = k.slice(0, -2);
      const w1 = header[pre + "w1"];
      const got = {};
      for (const p of parts) {
        const t = header[pre + p];
        if (!t || !Array.isArray(t.shape)) return null;
        got[p] = readTensor(view, base, t, room);
      }
      // the shape of w1 tells the sizes; `tidy` checks that the others agree
      if (w1.shape.length !== 2 || parts.some(p => !got[p]) || got.b2.length !== 1) return null;
      return tidy({ name: meta[pre + "name"], games: Number(meta[pre + "games"]), inputs: w1.shape[1], hidden: w1.shape[0], w1: got.w1, b1: got.b1, w2: got.w2, b2: got.b2[0] });
    }).filter(x => x);
  } catch (e) { return []; }
};
// Ask for one file of the kinds `accept` names and hand it to `use`. The chooser is never put
// on the page: made, clicked and forgotten.
const chooseFile = (accept, use) => {
  const input = document.createElement("input");
  input.type = "file";
  input.accept = accept;
  input.onchange = () => {
    const file = input.files && input.files[0];
    if (file) use(file);
  };
  input.click();
};
// The most brains a chosen file may hold; one with more is refused whole.
const importMax = 4096;
// A chosen file is JSON text or safetensors bytes; either way, hand over the brains in it.
export const pickBrains = f => () => chooseFile(".json,.safetensors,application/json", file =>
  file.arrayBuffer().then(buffer => {
    // JSON begins with { or [ (after any blanks); a safetensors file with the header's length.
    const first = new Uint8Array(buffer).find(c => c > 32);
    // text that does not parse as JSON is read as safetensors instead, as a file with such a start may be
    let json = null;
    if (first === 123 || first === 91) {
      try { json = JSON.parse(new TextDecoder().decode(buffer)); } catch (e) { json = null; }
    }
    const brains = json !== null ? brainsIn(json, importMax) : fromSafetensors(buffer, importMax);
    f(brains)();
  }));

// Let a file be chosen and hand over its text.
export const pickText = f => () => chooseFile(".json,application/json", file => file.text().then(text => f(text)()));
