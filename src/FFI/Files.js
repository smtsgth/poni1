// Weight files: JSON and safetensors, read and written in the browser.
// --- network files: plain JSON, readable by other tools -------------------
const finite = v => typeof v === "number" && isFinite(v);
const numbers = (a, n) => Array.isArray(a) && a.length === n && a.every(finite);
const plain = b => ({ format: "purujelly-brain", version: 1, name: b.name, games: b.games, inputs: b.net.inp, hidden: b.net.hid, w1: b.net.w1, b1: b.net.b1, w2: b.net.w2, b2: b.net.b2 });
const tidy = o => {
  if (!o || typeof o !== "object") return null;
  const inp = o.inputs, hid = o.hidden;
  if (!Number.isInteger(inp) || !Number.isInteger(hid) || inp < 1 || hid < 1) return null;
  if (!numbers(o.w1, inp * hid) || !numbers(o.b1, hid) || !numbers(o.w2, hid) || !finite(o.b2)) return null;
  return { name: typeof o.name === "string" ? o.name.slice(0, 12) : "", games: Number.isInteger(o.games) && o.games >= 0 ? o.games : 0, inp, hid, w1: o.w1, b1: o.b1, w2: o.w2, b2: o.b2 };
};
// compact for the saved slots, indented for files people may open
export const brainJson = b => JSON.stringify(plain(b));
export const brainFileJson = b => JSON.stringify(plain(b), null, 1);
export const brainsJson = bs => JSON.stringify({ format: "purujelly-brains", version: 1, brains: bs.map(plain) }, null, 1);
export const parseBrains = text => {
  try {
    const j = JSON.parse(text);
    const list = Array.isArray(j) ? j : j && Array.isArray(j.brains) ? j.brains : [j];
    return list.map(tidy).filter(x => x);
  } catch (e) { return []; }
};
const saveFile = (name, blob) => {
  const a = document.createElement("a");
  a.href = URL.createObjectURL(blob);
  a.download = name;
  document.body.appendChild(a);
  a.click();
  a.remove();
  setTimeout(() => URL.revokeObjectURL(a.href), 1000);
};
export const download = name => text => () => saveFile(name, new Blob([text], { type: "application/json" }));
// --- inside the app: the same safetensors, as base64 text, in exact 64-bit numbers ---
const toBase64 = bytes => {
  let s = "";
  for (let i = 0; i < bytes.length; i += 0x8000) s += String.fromCharCode.apply(null, bytes.subarray(i, i + 0x8000));
  return btoa(s);
};
const fromBase64 = text => Uint8Array.from(atob(text), c => c.charCodeAt(0));
export const brainBase64 = b => toBase64(safetensors([b], false, true));
export const parseBase64 = text => { try { return fromSafetensors(fromBase64(text).buffer); } catch (e) { return []; } };
export const downloadBytes = name => bytes => () => saveFile(name, new Blob([bytes], { type: "application/octet-stream" }));
// --- safetensors: 8-byte header size, a JSON header, then raw little-endian numbers ---
const enc = new TextEncoder();
const parts = ["w1", "b1", "w2", "b2"];
const shapeOf = (b, p) => p === "w1" ? [b.net.hid, b.net.inp] : p === "b2" ? [1] : [b.net.hid];
const dataOf = (b, p) => p === "b2" ? [b.net.b2] : b.net[p];
const safetensors = (bs, prefixed, wide) => {
  const width = wide ? 8 : 4;
  const header = { __metadata__: { format: prefixed ? "purujelly-brains" : "purujelly-brain" } };
  let size = 0;
  const entries = [];
  bs.forEach((b, i) => {
    const pre = prefixed ? i + "." : "";
    header.__metadata__[pre + "name"] = b.name;
    header.__metadata__[pre + "games"] = String(b.games);
    parts.forEach(p => {
      const data = dataOf(b, p);
      header[pre + p] = { dtype: wide ? "F64" : "F32", shape: shapeOf(b, p), data_offsets: [size, size + data.length * width] };
      entries.push([size, data]);
      size += data.length * width;
    });
  });
  let json = JSON.stringify(header);
  json += " ".repeat((8 - json.length % 8) % 8); // keep the numbers aligned
  const head = enc.encode(json);
  const out = new Uint8Array(8 + head.length + size);
  const view = new DataView(out.buffer);
  view.setBigUint64(0, BigInt(head.length), true);
  out.set(head, 8);
  entries.forEach(([at, data]) => data.forEach((v, k) => (wide ? view.setFloat64 : view.setFloat32).call(view, 8 + head.length + at + k * width, v, true)));
  return out;
};
export const brainBytes = b => safetensors([b], false, false);
export const brainsBytes = bs => safetensors(bs, true, false);
const readTensor = (view, base, t) => {
  const bytes = t.dtype === "F32" ? 4 : t.dtype === "F64" ? 8 : 0;
  const [from, to] = t.data_offsets || [];
  if (!bytes || !Number.isInteger(from) || !Number.isInteger(to) || to - from !== bytes * t.shape.reduce((x, y) => x * y, 1) || base + to > view.byteLength) return null;
  const out = [];
  for (let at = base + from; at < base + to; at += bytes) out.push(bytes === 4 ? view.getFloat32(at, true) : view.getFloat64(at, true));
  return out;
};
const fromSafetensors = buffer => {
  try {
    const view = new DataView(buffer);
    const n = Number(view.getBigUint64(0, true));
    if (n < 2 || 8 + n > buffer.byteLength) return [];
    const header = JSON.parse(new TextDecoder().decode(new Uint8Array(buffer, 8, n)));
    const meta = header.__metadata__ || {};
    const base = 8 + n;
    return Object.keys(header).filter(k => k.endsWith("w1") && k !== "__metadata__").map(k => {
      const pre = k.slice(0, -2);
      const w1 = header[pre + "w1"];
      const got = {};
      for (const p of parts) {
        const t = header[pre + p];
        if (!t || !Array.isArray(t.shape)) return null;
        got[p] = readTensor(view, base, t);
      }
      if (w1.shape.length !== 2 || parts.some(p => !got[p]) || got.b2.length !== 1) return null;
      return tidy({ name: meta[pre + "name"], games: Number(meta[pre + "games"]), inputs: w1.shape[1], hidden: w1.shape[0], w1: got.w1, b1: got.b1, w2: got.w2, b2: got.b2[0] });
    }).filter(x => x);
  } catch (e) { return []; }
};
// A chosen file is JSON text or safetensors bytes; either way, hand over the brains in it.
export const pickBrains = f => () => {
  const input = document.createElement("input");
  input.type = "file";
  input.accept = ".json,.safetensors,application/json";
  input.onchange = () => {
    const file = input.files && input.files[0];
    if (!file) return;
    file.arrayBuffer().then(buffer => {
      const first = new Uint8Array(buffer).find(c => c > 32);
      const brains = first === 123 || first === 91 ? parseBrains(new TextDecoder().decode(buffer)) : fromSafetensors(buffer);
      f(brains)();
    });
  };
  input.click();
};
