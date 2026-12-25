export const floats = text => Array.from(new Float32Array(Uint8Array.from(atob(text), c => c.charCodeAt(0)).buffer));

// One layer: `inputs` to `out` units, weights at `w[at]` (all of one input's together), offsets after them.
const layer = (w, at, inputs, out) => {
  const offsets = at + inputs.length * out;
  const sums = w.slice(offsets, offsets + out);
  for (let i = 0; i < inputs.length; i++) {
    const x = inputs[i];
    if (x !== 0) for (let j = 0, k = at + i * out; j < out; j++, k++) sums[j] += x * w[k];
  }
  return sums.map(s => (s > 0 ? s : 0.02 * s));
};

export const layers = w => hidden1 => hidden2 => inputs => {
  const first = layer(w, 0, inputs, hidden1);
  const at = (inputs.length + 1) * hidden1;
  const second = layer(w, at, first, hidden2);
  const out = at + (hidden1 + 1) * hidden2;
  let sum = w[out + hidden2];
  for (let k = 0; k < hidden2; k++) sum += second[k] * w[out + k];
  return sum;
};
