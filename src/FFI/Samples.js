// Samples of the teacher's decisions as text, to pass between a worker and the page.
export const encode = xs => JSON.stringify(xs, (k, v) => typeof v === "number" ? Math.round(v * 10000) / 10000 : v);
export const decode = text => { try { return JSON.parse(text); } catch (e) { return []; } };
