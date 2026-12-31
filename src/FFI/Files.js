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
// be read are left out.
export const parseBrains = text => {
  try {
    const j = JSON.parse(text);
    const list = Array.isArray(j) ? j : j && Array.isArray(j.brains) ? j.brains : [j];
    return list.map(tidy).filter(x => x);
  } catch (e) { return []; }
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
export const download = name => text => () => saveFile(name, new Blob([text], { type: "application/json" }));
// --- inside the app: the same safetensors, as base64 text, in exact 64-bit numbers ---
// Bytes as text. They go in pieces, as a function can be given only so many arguments at once.
const toBase64 = bytes => {
  let s = "";
  for (let i = 0; i < bytes.length; i += 0x8000) s += String.fromCharCode.apply(null, bytes.subarray(i, i + 0x8000));
  return btoa(s);
};
const fromBase64 = text => Uint8Array.from(atob(text), c => c.charCodeAt(0));
// 64-bit numbers here, so that learning goes on from exactly where it stood.
export const brainBase64 = b => toBase64(safetensors([b], false, true));
export const parseBase64 = text => { try { return fromSafetensors(fromBase64(text).buffer); } catch (e) { return []; } };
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
// The numbers of one tensor, or null if it is of another type than these two, its size does not
// fit its shape, or it would reach past the end of the file.
const readTensor = (view, base, t) => {
  const bytes = { F32: 4, F64: 8 }[t.dtype];
  const [from, to] = t.data_offsets || [];
  if (!bytes || !Number.isInteger(from) || !Number.isInteger(to)) return null;
  // how many numbers the shape asks for
  const count = t.shape.reduce((x, y) => x * y, 1);
  if (to - from !== bytes * count || base + to > view.byteLength) return null;
  const out = [];
  for (let at = base + from; at < base + to; at += bytes) out.push(bytes === 4 ? view.getFloat32(at, true) : view.getFloat64(at, true));
  return out;
};
// Read such a file, wherever it comes from: every tensor whose name ends in "w1" begins a brain,
// and the text before that is its prefix.
const fromSafetensors = buffer => {
  try {
    const view = new DataView(buffer);
    // the length of the header; what is no such file mostly gives nonsense here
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
      // the shape of w1 tells the sizes; `tidy` checks that the others agree
      if (w1.shape.length !== 2 || parts.some(p => !got[p]) || got.b2.length !== 1) return null;
      return tidy({ name: meta[pre + "name"], games: Number(meta[pre + "games"]), inputs: w1.shape[1], hidden: w1.shape[0], w1: got.w1, b1: got.b1, w2: got.w2, b2: got.b2[0] });
    }).filter(x => x);
  } catch (e) { return []; }
};
// A chosen file is JSON text or safetensors bytes; either way, hand over the brains in it.
export const pickBrains = f => () => {
  // a file chooser that is never put on the page: made, clicked and forgotten
  const input = document.createElement("input");
  input.type = "file";
  input.accept = ".json,.safetensors,application/json";
  input.onchange = () => {
    const file = input.files && input.files[0];
    if (!file) return;
    file.arrayBuffer().then(buffer => {
      // JSON begins with { or [ (after any blanks); a safetensors file with the header's length.
      const first = new Uint8Array(buffer).find(c => c > 32);
      const brains = first === 123 || first === 91 ? parseBrains(new TextDecoder().decode(buffer)) : fromSafetensors(buffer);
      f(brains)();
    });
  };
  input.click();
};

// --- sharing through a gist: one secret gist of the token's owner holds the weights ----

const api = "https://api.github.com";

// A request to GitHub; what fails throws the status it was answered with (0: no answer).
const ask = async (token, path, method, body) => {
  let res;
  try {
    res = await fetch(api + path, {
      method: method || "GET", cache: "no-store", body: body && JSON.stringify(body),
      headers: { Authorization: "Bearer " + token, Accept: "application/vnd.github+json" },
    });
  } catch (e) { throw 0; }
  if (!res.ok) throw res.status;
  return res.json();
};

// The gist that has a file of that name, or null. The list comes a hundred at a time.
const findGist = async (token, file) => {
  for (let page = 1; page <= 10; page++) {
    const list = await ask(token, "/gists?per_page=100&page=" + page);
    const found = list.find(g => g.files && g.files[file]);
    if (found) return found.id;
    if (list.length < 100) break;
  }
  return null;
};

// The weights in that file. A long file is cut short in the answer and has to be fetched by
// itself. A file that is no JSON must not be written over, so it counts as a failure.
const readGist = async (token, id, file) => {
  const f = (await ask(token, "/gists/" + id)).files[file];
  let text = f.content;
  try {
    if (f.truncated) text = await (await fetch(f.raw_url, { cache: "no-store" })).text();
    JSON.parse(text);
  } catch (e) { throw 422; }
  return parseBrains(text);
};

// Weights of one name are taken to be the same ones: the copy that has played more games wins,
// and of equals the one here. `incoming` are those to store here, `sent` how many the gist gets.
const merge = (there, here) => {
  const all = new Map();
  for (const b of there) if (!all.has(b.name) || b.games > all.get(b.name).games) all.set(b.name, b);
  const mine = new Map();
  for (const b of here) if (!mine.has(b.name) || b.games > mine.get(b.name).games) mine.set(b.name, b);
  const incoming = [...all.values()].filter(b => !mine.has(b.name) || b.games > mine.get(b.name).games);
  let sent = 0;
  for (const b of mine.values()) if (!all.has(b.name) || b.games >= all.get(b.name).games) {
    if (!all.has(b.name) || brainBase64(b) !== brainBase64(all.get(b.name))) sent++;
    all.set(b.name, b);
  }
  return { incoming, sent, all: [...all.values()] };
};

export const syncGist = file => token => here => done => failed => () => {
  (async () => {
    const id = await findGist(token, file);
    const m = merge(id ? await readGist(token, id, file) : [], here);
    const files = { [file]: { content: brainsJson(m.all) } };
    if (!id) { if (m.all.length) await ask(token, "/gists", "POST", { public: false, files }); }
    else if (m.sent) await ask(token, "/gists/" + id, "PATCH", { files });
    return { incoming: m.incoming, sent: m.sent };
  })().then(r => done(r)(), e => failed(typeof e === "number" ? e : 0)());
};
