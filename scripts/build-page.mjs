// Makes index.html from src/page.html: each {{name}} there is replaced by the words of that
// name in data/page.json, or in data/text.json for the few that the game shows again later.
import { readFileSync, writeFileSync } from "node:fs";

const at = path => new URL("../" + path, import.meta.url);
const words = path => JSON.parse(readFileSync(at(path), "utf8"));
const page = words("data/page.json");
const all = { ...words("data/text.json"), ...page };

const problems = [], used = new Set();
const html = readFileSync(at("src/page.html"), "utf8").replace(/\{\{(\w+)\}\}/g, (_, name) => {
  used.add(name);
  if (typeof all[name] !== "string") problems.push(`${name}: missing or not text`);
  return all[name];
});
for (const name in page) if (!used.has(name)) problems.push(`${name}: src/page.html does not use this name`);

if (problems.length) {
  console.error("data/page.json:\n  " + problems.join("\n  "));
  process.exit(1);
}
writeFileSync(at("index.html"), html);
