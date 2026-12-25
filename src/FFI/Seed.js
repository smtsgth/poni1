// The chain sizes are small and fixed, so plain loops over one scratch board do.

export const longestChainBy = (cols, rows, firstRow, colours, garbage, groupSize, grid) => {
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
      if (x > 0 && !seen[j - 1] && g[j - 1] === c) { seen[j - 1] = 1; group[n++] = j - 1; }
      if (x < cols - 1 && !seen[j + 1] && g[j + 1] === c) { seen[j + 1] = 1; group[n++] = j + 1; }
      if (j - cols >= firstRow * cols && !seen[j - cols] && g[j - cols] === c) { seen[j - cols] = 1; group[n++] = j - cols; }
      if (j + cols < size && !seen[j + cols] && g[j + cols] === c) { seen[j + cols] = 1; group[n++] = j + cols; }
    }
    return n;
  };
  const spill = j => { if (g[j] === garbage) pop[j] = 1; };
  const chains = () => {
    for (let chain = 0; ; chain++) {
      seen.fill(0);
      pop.fill(0);
      let any = false;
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
      if (!any) return chain;
      for (let x = 0; x < cols; x++) {
        let to = x + (rows - 1) * cols;
        for (let j = to; j >= 0; j -= cols) {
          if (g[j] >= 0 && !pop[j]) { g[to] = g[j]; to -= cols; }
        }
        for (; to >= 0; to -= cols) g[to] = -1;
      }
    }
  };
  let best = 0;
  for (let x = 0; x < cols; x++) {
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
      if (flood(at) < groupSize) continue;
      best = Math.max(best, chains());
    }
  }
  return best;
};
