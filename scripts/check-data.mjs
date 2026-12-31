// Checks data/*.json before a build: the compiler cannot see inside those files. Every value
// a module takes from them (`foreign import name :: Type` in src/Jelly/X.purs, listed in
// X.js) must be there and be of that type, and nothing may be in a file that no module takes.
import { readFileSync, readdirSync } from "node:fs";

// the repository, a file of it as text, the modules that may take data, and what is wrong
const root = new URL("../", import.meta.url);
const read = path => readFileSync(new URL(path, root), "utf8");
const modules = readdirSync(new URL("src/Jelly/", root)).filter(f => f.endsWith(".purs")).map(f => f.slice(0, -5));
const problems = [];

// A top-level declaration runs on over the lines that are indented.
const declarations = (text, start) =>
  [...text.replace(/--.*/g, "").matchAll(new RegExp(`^${start}((?:.*\\n)(?:[ \\t]+.*\\n)*)`, "gm"))];

// ---- types, read into functions that check a value and note what is wrong ----

const wrong = (path, wanted, v) => problems.push(`${path}: should be ${wanted}, but is ${JSON.stringify(v) ?? "missing"}`);
// a check is a function of a value and its path (for the message); these are the simplest
const plain = {
  Int: (v, path) => { if (!Number.isInteger(v)) wrong(path, "a whole number", v); },
  Number: (v, path) => { if (typeof v !== "number") wrong(path, "a number", v); },
  String: (v, path) => { if (typeof v !== "string") wrong(path, "text", v); },
  Boolean: (v, path) => { if (typeof v !== "boolean") wrong(path, "true or false", v); },
};

// Reads a type as PureScript writes it and gives the check for it. `names` gives the check for a
// name; one that has a `takes` still wants another type after it, as Array does.
const reader = (text, names) => {
  const tokens = text.match(/[A-Za-z_]\w*|::|[{}(),]/g) ?? [];
  let at = 0;
  // a type in brackets, a record, or a name
  const atom = () => {
    const t = tokens[at++];
    if (t === "(") { const inner = type(); at++; return inner; }
    if (t === "{") {
      const fields = {};
      while (tokens[at] !== "}") {
        if (tokens[at] === ",") at++;
        const name = tokens[at];
        // (over the name and its "::")
        at += 2;
        fields[name] = type();
      }
      at++;
      return record(fields);
    }
    return names(t);
  };
  // an atom, with the type it takes if it wants one
  const type = () => {
    const head = tokens[at];
    const first = atom();
    if (typeof first === "function" && !first.takes) return first;
    if (!first.takes) throw new Error(`unknown type ${head}`);
    return first.takes(atom());
  };
  return type();
};

// A record: every field there and right, and no field that the type does not know.
const record = fields => (v, path) => {
  if (typeof v !== "object" || v === null || Array.isArray(v)) return wrong(path, "a group of named values", v);
  for (const [name, check] of Object.entries(fields)) check(v[name], `${path}.${name}`);
  for (const name of Object.keys(v)) if (!(name in fields)) problems.push(`${path}.${name}: nothing uses this name`);
};

// Array: every item is checked.
const list = { takes: check => (v, path) =>
  Array.isArray(v) ? v.forEach((x, i) => check(x, `${path}[${i}]`)) : wrong(path, "a list", v) };

// `type Name a = ...` of each module; a name is looked up in its own module first.
const aliases = {};
for (const m of modules) {
  aliases[m] = {};
  for (const [, body] of declarations(read(`src/Jelly/${m}.purs`), "type ")) {
    const [, name, arg, text] = body.match(/^(\w+)(?: (\w+))? =([^]*)/) ?? [];
    if (name) aliases[m][name] = { m, arg, text };
  }
}

// The check for the name t as module m means it. An alias with a parameter puts the given type in
// its place.
const lookUp = m => t => {
  if (plain[t]) return plain[t];
  if (t === "Array") return list;
  const alias = aliases[m][t] ?? Object.values(aliases).find(a => a[t])?.[t];
  if (!alias) throw new Error(`unknown type ${t}`);
  return alias.arg
    ? { takes: check => reader(alias.text, u => (u === alias.arg ? check : lookUp(alias.m)(u))) }
    : reader(alias.text, lookUp(alias.m));
};

// ---- the files ----

for (const m of modules) {
  let js;
  // a module without a .js takes nothing from the data
  try { js = read(`src/Jelly/${m}.js`); } catch { continue; }
  const types = Object.fromEntries(declarations(read(`src/Jelly/${m}.purs`), "foreign import ")
    .map(([, d]) => [d.match(/^\w+/)[0], d.replace(/^\w+\s*::/, "")]));
  for (const [, name, file] of js.matchAll(/^import (\w+) from "\.\.\/\.\.\/(data\/\w+\.json)"/gm)) {
    const data = JSON.parse(read(file));
    // `export const { a, b } = file` takes values by name; otherwise the file is one value
    const list = js.match(new RegExp(`export const \\{([^}]*)\\} = ${name};`));
    // each value taken is checked against its type, and none may be left over
    const used = list ? list[1].split(",").map(s => s.trim()).filter(Boolean) : [name];
    const values = list ? data : { [name]: data };
    for (const n of used)
      if (types[n]) reader(types[n], lookUp(m))(values[n], `${file} ${n}`);
      else problems.push(`${m}.js: ${n} has no type in ${m}.purs`);
    for (const n of Object.keys(values)) if (!used.includes(n)) problems.push(`${file} ${n}: nothing uses this name`);
  }
}

// ---- the patterns of data/text.json: their places must be the ones Text.purs fills in ----

const { patterns } = JSON.parse(read("data/text.json"));
const places = text => [...new Set(text.match(/\{\w*\}?/g) ?? [])].sort().join(" ");
// a place is {name}; those a pattern needs are read from the call that fills it in
const filled = {};
for (const [, name, values] of read("src/Jelly/Text.purs").matchAll(/fill patterns\.(\w+)\s+\[([^\]]*)\]/g))
  filled[name] = places([...values.matchAll(/(?:v|num) "(\w+)"/g)].map(m => `{${m[1]}}`).join(""));
for (const [name, text] of Object.entries(patterns))
  if (typeof text === "string" && places(text) !== filled[name])
    problems.push(`data/text.json patterns.${name}: should have the places ${filled[name]}, but has ${places(text) || "none"}`);

// ---- the patterns of data/songs.json: a bar of 16 steps, in the marks Music.purs knows ----

const { songs, form } = JSON.parse(read("data/songs.json"));
if (!form.length || form.some(t => !/^[ABC]$/.test(t))) problems.push('data/songs.json form: should list "A", "B" and "C"');
for (const s of songs)
  for (const [name, bars] of Object.entries({ bassP: s.bassP, comp: s.comp, kick: s.kick, snare: s.snare, hat: s.hat, cells: s.cells, cad: s.cad }))
    for (const bar of [bars].flat())
      if (!(name === "bassP" ? /^[R358.]{16}$/ : /^[x.]{16}$/).test(bar))
        problems.push(`data/songs.json ${s.name} ${name}: should be 16 steps of ${name === "bassP" ? "R, 3, 5, 8" : "x"} and ".", but is "${bar}"`);

for (const [name, scale] of Object.entries(JSON.parse(read("data/songs.json")).scales))
  if (scale.length !== 7) problems.push(`data/songs.json scales.${name}: should have 7 notes, but has ${scale.length}`);

// ---- what the data only names: the rules for the boards' patterns, and the recorded instruments ----

const there = path => { try { read(path); return true; } catch { return false; } };
const codes = JSON.parse(read("data/look.json")).tiles.map(t => t.code);
const css = read("css/tiles.css");
const rules = [...css.matchAll(/^\[data-tile=(\w+)\]/gm)].map(m => m[1]);
for (const c of codes) if (!rules.includes(c)) problems.push(`css/tiles.css: no rule for the pattern "${c}" of data/look.json`);
for (const r of rules) if (!codes.includes(r)) problems.push(`css/tiles.css: data/look.json has no pattern "${r}"`);
for (const [, path] of css.matchAll(/url\("\.\.\/([^"]+)"\)/g)) if (!there(path)) problems.push(`css/tiles.css: ${path} is missing`);
const style = read("css/style.css"), theme = read("css/theme.css").replace(/\/\*[^]*?\*\//g, "");
const named = new Set([...theme.matchAll(/(--[\w-]+):/g)].map(m => m[1])), view = read("src/Jelly/View.purs");
for (const [, name] of (theme + css + style).matchAll(/var\((--[\w-]+)/g))
  if (!named.has(name) && name !== "--tip") problems.push(`css/theme.css: ${name} is used but not set`);
for (const name of named)
  if (!`${theme}${style}`.includes(`var(${name})`) && !view.includes(`"${name}"`)) problems.push(`css/theme.css ${name}: nothing uses this name`);
// every instrument that a song or the sound settings name needs its recording
const known = JSON.parse(read("data/sounds.json")).instruments.map(i => i.name);
for (const s of songs)
  for (const part of ["lead", "alt", "chord", "bass", "arp", "pad"])
    if (s[part] && !there(`sounds/${s[part]}.js`)) problems.push(`data/songs.json ${s.name} ${part}: sounds/${s[part]}.js is missing`);
for (const name of known) if (!there(`sounds/${name}.js`)) problems.push(`data/sounds.json instruments: sounds/${name}.js is missing`);

if (problems.length) {
  console.error("data files:\n  " + problems.join("\n  "));
  process.exit(1);
}
