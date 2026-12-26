// Paints every picture of data/paintings.json on a canvas that only listens, to find the lines
// that cannot be read before a build ends. Needs the compiled modules (`spago build`).
import { paint, pictures } from "../output/Jelly.Paintings/index.js";

const colour = /^(#([0-9a-f]{3}|[0-9a-f]{6})|rgba\(\d+,\d+,\d+,(\d*\.)?\d+\))$/;
let faults = [];
const listen = (name, args) => {
  for (const a of args.flat())
    if (typeof a === "number" && !Number.isFinite(a)) faults.push(`${name} is given ${a}`);
  if (name === "addColorStop" && !colour.test(args[1])) faults.push(`${args[1]} is not a colour`);
};
const canvas = new Proxy({}, {
  get: (_, name) => (...args) => { listen(String(name), args); return canvas; },
  set: (_, name, v) => {
    if (typeof v === "number") listen(String(name), [v]);
    if (/Style$/.test(String(name)) && typeof v === "string" && !colour.test(v)) faults.push(`${v} is not a colour`);
    return true;
  },
});

let failed = false;
for (const p of pictures) {
  faults = [];
  // a wide window and a narrow one
  for (const [w, h, s] of [[1920, 1080, 110], [390, 844, 48]])
    try { paint(p)(canvas)(w)(h)(s)(); } catch (e) { faults.push(e.message); }
  for (const f of new Set(faults)) { failed = true; console.error(`data/paintings.json ${p.name}: ${f}`); }
}
process.exit(failed ? 1 : 0);
