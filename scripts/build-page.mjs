// Makes index.html from src/page.html: each {{name}} there is replaced by the words of that
// name in data/page.json, or in data/text.json for the few that the game shows again later. The
// words may name others in the same way: what the game is called is written once, as "title",
// and the README's heading is set from it too.
import { readFileSync, writeFileSync } from "node:fs";

const at = path => new URL("../" + path, import.meta.url);
const words = path => JSON.parse(readFileSync(at(path), "utf8"));
const page = words("data/page.json");
const all = { ...words("data/text.json"), ...page };

const problems = [], used = new Set();
const fill = (text, within = []) => text.replace(/\{\{(\w+)\}\}/g, (_, name) => {
  used.add(name);
  if (typeof all[name] !== "string") problems.push(`${name}: missing or not text`);
  else if (within.includes(name)) problems.push(`${name}: contains itself`);
  else return fill(all[name], [...within, name]);
  return "";
});
const html = fill(readFileSync(at("src/page.html"), "utf8"));
for (const name in page) if (!used.has(name)) problems.push(`${name}: src/page.html does not use this name`);

if (problems.length) {
  console.error("data/page.json:\n  " + problems.join("\n  "));
  process.exit(1);
}
writeFileSync(at("index.html"), html);
const readme = readFileSync(at("README.md"), "utf8"), named = readme.replace(/^# .*/, () => "# " + page.title);
if (named !== readme) writeFileSync(at("README.md"), named);
