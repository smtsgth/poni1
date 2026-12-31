// Loops that run very many times: see Loops.purs for what each function answers.
// The bytes that a base64 text stands for.
const bytes = text => Uint8Array.from(atob(text), c => c.charCodeAt(0)).buffer;
// as an ArrayBuffer, for the sound files
export const base64Bytes = text => () => bytes(text);
// as 32-bit numbers, for the networks that come with the game
export const floats = text => Array.from(new Float32Array(bytes(text)));

// One layer: `inputs` to `out` units, weights at `w[at]` (all of one input's together), offsets after them.
const layer = (leak, w, at, inputs, out) => {
  // start from the offsets and add what each input brings; an input of 0 brings nothing
  const offsets = at + inputs.length * out;
  const sums = w.slice(offsets, offsets + out);
  for (let i = 0; i < inputs.length; i++) {
    const x = inputs[i];
    if (x !== 0) for (let j = 0, k = at + i * out; j < out; j++, k++) sums[j] += x * w[k];
  }
  // what is negative passes only weakly
  return sums.map(s => (s > 0 ? s : leak * s));
};

// A network of two hidden layers and one output, run on `inputs`.
export const layers = leak => w => hidden1 => hidden2 => inputs => {
  // the weights lie one layer after the other in `w`: skip what the layers before have used
  const first = layer(leak, w, 0, inputs, hidden1);
  const at = (inputs.length + 1) * hidden1;
  const second = layer(leak, w, at, first, hidden2);
  const out = at + (hidden1 + 1) * hidden2;
  // the output: its offset, then the second layer weighed
  let sum = w[out + hidden2];
  for (let k = 0; k < hidden2; k++) sum += second[k] * w[out + k];
  return sum;
};

// The connected cells of one colour, garbage left out, as lists of cell indexes.
export const groupsBy = (cols, rows, firstRow, garbage, grid) => {
  const size = cols * rows, top = firstRow * cols;
  const seen = new Uint8Array(size), stack = [], groups = [];
  // take cell j in, if it is of colour c and not in a group yet
  const visit = (j, c) => {
    if (grid[j] === c && !seen[j]) { seen[j] = 1; stack.push(j); }
  };
  for (let i = top; i < size; i++) {
    const c = grid[i];
    if (seen[i] || c < 0 || c === garbage) continue;
    // a cell not seen yet begins a group; it grows until no cell is left to look around
    const group = [];
    seen[i] = 1;
    stack.push(i);
    while (stack.length) {
      const j = stack.pop(), x = j % cols;
      group.push(j);
      // its neighbours: right, left, below, above (none beyond the edges or in the hidden rows).
      // The order of the cells in a group follows from this, and a chain's word is put at the first
      if (x < cols - 1) visit(j + 1, c);
      if (x > 0) visit(j - 1, c);
      if (j + cols < size) visit(j + cols, c);
      if (j - cols >= top) visit(j - cols, c);
    }
    groups.push(group);
  }
  return groups;
};

// Lets every column of `g` fall to the bottom, without the cells marked in `gone`.
const fall = (cols, rows, gone, g) => {
  for (let x = 0; x < cols; x++) {
    // what stays goes to the lowest place still free in its column (`to`), the rest is emptied
    let to = x + (rows - 1) * cols;
    for (let j = to; j >= 0; j -= cols) {
      if (g[j] >= 0 && !gone[j]) { g[to] = g[j]; to -= cols; }
    }
    for (; to >= 0; to -= cols) g[to] = -1;
  }
};

// The grid without these cells, every column fallen to the bottom.
export const without = (cols, rows, cells, grid) => {
  const g = grid.slice(), gone = new Uint8Array(g.length);
  for (const i of cells) gone[i] = 1;
  fall(cols, rows, gone, g);
  return g;
};

// Every jelly that could be dropped on top of a column: the longest chain one of them sets
// off (`best`), and how many of them set off two links or more (`ways`).
export const dropsBy = (cols, rows, firstRow, colours, garbage, groupSize, grid) => {
  // `g` is the board that is played on, `seen` the cells already in a group, `pop` those that go,
  // and `group` the cells of the group found last (made once here, as making them costs time)
  const size = cols * rows;
  const g = new Int8Array(size), seen = new Uint8Array(size), pop = new Uint8Array(size);
  const group = new Int16Array(size);
  // the connected cells of one colour from `i`, in `group`; how many
  const flood = i => {
    const c = g[i];
    let n = 0;
    group[n++] = i;
    seen[i] = 1;
    for (let k = 0; k < n; k++) {
      const j = group[k], x = j % cols;
      // left, right, above, below: whoever is of the colour joins the list, which is read on to
      // its growing end
      if (x > 0 && !seen[j - 1] && g[j - 1] === c) { seen[j - 1] = 1; group[n++] = j - 1; }
      if (x < cols - 1 && !seen[j + 1] && g[j + 1] === c) { seen[j + 1] = 1; group[n++] = j + 1; }
      if (j - cols >= firstRow * cols && !seen[j - cols] && g[j - cols] === c) { seen[j - cols] = 1; group[n++] = j - cols; }
      if (j + cols < size && !seen[j + cols] && g[j + cols] === c) { seen[j + cols] = 1; group[n++] = j + cols; }
    }
    return n;
  };
  // garbage beside a popping jelly goes with it
  const spill = j => { if (g[j] === garbage) pop[j] = 1; };
  // play `g` out until nothing more pops; how many links that took
  const chains = () => {
    for (let chain = 0; ; chain++) {
      seen.fill(0);
      pop.fill(0);
      let any = false;
      // find every group once, and mark the big ones with the garbage around them
      for (let i = firstRow * cols; i < size; i++) {
        if (seen[i] || g[i] < 0 || g[i] === garbage) continue;
        const n = flood(i);
        if (n < groupSize) continue;
        any = true;
        for (let k = 0; k < n; k++) {
          const j = group[k], x = j % cols;
          pop[j] = 1;
          if (x > 0) spill(j - 1);
          if (x < cols - 1) spill(j + 1);
          if (j - cols >= firstRow * cols) spill(j - cols);
          if (j + cols < size) spill(j + cols);
        }
      }
      // nothing went: the chain is over
      if (!any) return chain;
      fall(cols, rows, pop, g);
    }
  };
  // try every colour on top of every column
  let best = 0, ways = 0;
  for (let x = 0; x < cols; x++) {
    // the lowest empty cell of the column; one that would land out of sight does not count
    let y = rows - 1;
    while (y >= 0 && grid[x + y * cols] >= 0) y--;
    if (y < firstRow) continue;
    const at = x + y * cols;
    for (let c = 0; c < colours; c++) {
      // only a colour that already sits beside the landing spot can make a group
      if (!((x > 0 && grid[at - 1] === c) || (x < cols - 1 && grid[at + 1] === c) || (y < rows - 1 && grid[at + cols] === c))) continue;
      g.set(grid);
      g[at] = c;
      seen.fill(0);
      // no group, no chain: only then is the whole board worth playing out
      if (flood(at) < groupSize) continue;
      const n = chains();
      best = Math.max(best, n);
      if (n >= 2) ways++;
    }
  }
  return { best, ways };
};

// ---- planes of cells (`Jelly.Tactics.Plane`) ----
// Two columns share a number, the first in its lower half; bit h of a half is the cell h rows up.
// The numbers are handled one by one here instead of as planes, which would be made anew for
// every step.
const ALL = 0x1FFF1FFF;

// The cells of (ma, mb, mc) joined to the seed (a, b, c).
const grow = (a, b, c, ma, mb, mc) => {
  for (;;) {
    // the cells themselves and those above, below, to the left and to the right of them
    const na = (a | ((a << 1) & ALL) | ((a >>> 1) & ALL) | (a >>> 16) | (b << 16) | (a << 16)) & ma;
    const nb = (b | ((b << 1) & ALL) | ((b >>> 1) & ALL) | (b >>> 16) | (c << 16) | (b << 16) | (a >>> 16)) & mb;
    const nc = (c | ((c << 1) & ALL) | ((c >>> 1) & ALL) | (c >>> 16) | (c << 16) | (b >>> 16)) & mc;
    if (na === a && nb === b && nc === c) return { a, b, c };
    a = na; b = nb; c = nc;
  }
};
// The same for the planes as PureScript holds them.
export const flood = seed => mask => grow(seed.a, seed.b, seed.c, mask.a, mask.b, mask.c);

// Which cells have three neighbours of their colour at least (`three`), and which two (`two`),
// from those with one below (u), above (d) and to either side (l, r).
const three = (u, d, l, r) => (u & d & (l | r)) | (l & r & (u | d));
const two = (u, d, l, r) => (u & d) | (l & r) | ((u | d) & (l | r));

// The cells of the colour's plane `m` that are in groups of four or more. Rather than filling
// from every cell, it fills only from where such a group must have a cell.
export const vanishing = m => {
  const { a, b, c } = m;
  const ua = a & (a << 1) & ALL, ub = b & (b << 1) & ALL, uc = c & (c << 1) & ALL;
  const da = a & (a >>> 1) & ALL, db = b & (b >>> 1) & ALL, dc = c & (c >>> 1) & ALL;
  const la = a & ((a >>> 16) | (b << 16)), lb = b & ((b >>> 16) | (c << 16)), lc = c & (c >>> 16);
  const ra = a & (a << 16), rb = b & ((b << 16) | (a >>> 16)), rc = c & ((c << 16) | (b >>> 16));
  const ta = two(ua, da, la, ra), tb = two(ub, db, lb, rb), tc = two(uc, dc, lc, rc);
  // where a group of four must have a cell: one with three neighbours, or two beside each other
  // with two
  const sa = three(ua, da, la, ra) | (ta & (((ta << 1) & ALL) | (ta >>> 16) | (tb << 16)));
  const sb = three(ub, db, lb, rb) | (tb & (((tb << 1) & ALL) | (tb >>> 16) | (tc << 16)));
  const sc = three(uc, dc, lc, rc) | (tc & (((tc << 1) & ALL) | (tc >>> 16)));
  return (sa | sb | sc) === 0 ? { a: 0, b: 0, c: 0 } : grow(sa, sb, sc, a, b, c);
};

// A column without the cells of `gone`, those above them moved down: the lowest cell to go
// first, what is under it stays and what is over it comes down by one.
const squeeze = (v, gone) => {
  while (gone !== 0) {
    const first = gone & -gone, under = first - 1;
    v = (v & under) | ((v >>> 1) & ~under);
    gone = (gone & ~first) >>> 1;
  }
  return v;
};
const squeezeTwo = (v, gone) => gone === 0 ? v
  : squeeze(v & 0xFFFF, gone & 0xFFFF) | (squeeze(v >>> 16, gone >>> 16) << 16);
// A whole plane without the cells of `gone`.
export const squeezeP = m => gone => ({ a: squeezeTwo(m.a, gone.a), b: squeezeTwo(m.b, gone.b), c: squeezeTwo(m.c, gone.c) });
