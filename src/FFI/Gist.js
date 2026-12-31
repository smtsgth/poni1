// Texts shared between devices: files of one secret gist that belongs to the token's owner.
const api = "https://api.github.com";

// A request to GitHub. What fails is thrown as the status it was answered with (0: no answer).
const ask = async (token, path, method, body) => {
  let res;
  try {
    res = await fetch(api + path, {
      method: method || "GET", cache: "no-store", body: body && JSON.stringify(body),
      headers: { Authorization: "Bearer " + token, Accept: "application/vnd.github+json" },
    });
  } catch (e) { throw new Error("0"); }
  if (!res.ok) throw new Error(String(res.status));
  return res.json();
};

// The gist that holds any of these files, or null. The list comes a hundred at a time.
const findGist = async (token, names) => {
  for (let page = 1; page <= 10; page++) {
    const list = await ask(token, "/gists?per_page=100&page=" + page);
    const found = list.find(g => g.files && names.some(n => g.files[n]));
    if (found) return found.id;
    if (list.length < 100) break;
  }
  return null;
};

// The text of one of the files, "" if there is none yet. A long one is cut short in the answer
// and has to be fetched by itself. One that is no JSON must not be written over, so it fails.
export const getFile = token => names => name => async () => {
  const id = await findGist(token, names);
  const f = id && (await ask(token, "/gists/" + id)).files[name];
  if (!f) return "";
  try {
    const text = f.truncated ? await (await fetch(f.raw_url, { cache: "no-store" })).text() : f.content;
    JSON.parse(text);
    return text;
  } catch (e) { throw new Error("422"); }
};

// Write one of the files, making the gist if there is none.
export const putFile = token => names => name => text => async () => {
  const id = await findGist(token, names);
  const files = { [name]: { content: text } };
  if (id) await ask(token, "/gists/" + id, "PATCH", { files });
  else await ask(token, "/gists", "POST", { public: false, files });
};

// Named texts as one JSON object, and back (what is not a text is left out).
export const writeTexts = list => JSON.stringify(Object.fromEntries(list.map(x => [x.name, x.text])));
// (what is no such object gives no texts)
export const readTexts = json => {
  try {
    return Object.entries(JSON.parse(json)).filter(e => typeof e[1] === "string").map(([name, text]) => ({ name, text }));
  } catch (e) { return []; }
};
