// The browser calls the PureScript libraries do not cover.
export const toDataURL = (cv) => () => cv.toDataURL("image/jpeg", 0.85);
export const gamepads = () => { try { return Array.from(navigator.getGamepads ? navigator.getGamepads() : []); } catch (e) { return []; } };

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
export const brainJson = b => JSON.stringify(plain(b), null, 1);
export const brainsJson = bs => JSON.stringify({ format: "purujelly-brains", version: 1, brains: bs.map(plain) }, null, 1);
export const parseBrains = text => {
  try {
    const j = JSON.parse(text);
    const list = Array.isArray(j) ? j : j && Array.isArray(j.brains) ? j.brains : [j];
    return list.map(tidy).filter(x => x);
  } catch (e) { return []; }
};
export const download = name => text => () => {
  const a = document.createElement("a");
  a.href = URL.createObjectURL(new Blob([text], { type: "application/json" }));
  a.download = name;
  document.body.appendChild(a);
  a.click();
  a.remove();
  setTimeout(() => URL.revokeObjectURL(a.href), 1000);
};
export const pickText = f => () => {
  const input = document.createElement("input");
  input.type = "file";
  input.accept = ".json,application/json";
  input.onchange = () => {
    const file = input.files && input.files[0];
    if (file) file.text().then(t => f(t)());
  };
  input.click();
};
