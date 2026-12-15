// Thin canvas 2D bindings used by the PureScript renderer.
export const getContext = cv => () => cv.getContext("2d");
export const fillStyle = c => s => () => { c.fillStyle = s; };
export const strokeStyle = c => s => () => { c.strokeStyle = s; };
export const lineWidth = c => w => () => { c.lineWidth = w; };
export const roundCaps = c => () => { c.lineCap = "round"; c.lineJoin = "round"; };
export const globalAlpha = c => a => () => { c.globalAlpha = a; };
export const beginPath = c => () => c.beginPath();
export const closePath = c => () => c.closePath();
export const moveTo = c => x => y => () => c.moveTo(x, y);
export const lineTo = c => x => y => () => c.lineTo(x, y);
export const quadTo = c => cx => cy => x => y => () => c.quadraticCurveTo(cx, cy, x, y);
export const arc = c => x => y => r => a0 => a1 => () => c.arc(x, y, Math.max(0, r), a0, a1);
export const ellipse = c => x => y => rx => ry => rot => () => c.ellipse(x, y, Math.max(0, rx), Math.max(0, ry), rot, 0, 7);
export const roundRect = c => x => y => w => h => r => () => c.roundRect(x, y, w, h, Math.max(0, r));
export const fill = c => () => c.fill();
export const stroke = c => () => c.stroke();
export const save = c => () => c.save();
export const restore = c => () => c.restore();
export const translate = c => x => y => () => c.translate(x, y);
export const scale = c => x => y => () => c.scale(x, y);
export const fillRect = c => x => y => w => h => () => c.fillRect(x, y, w, h);
export const clearRect = c => x => y => w => h => () => c.clearRect(x, y, w, h);
export const shadow = c => col => blur => () => { c.shadowColor = col; c.shadowBlur = blur; };
const grad = (g, stops) => { for (const s of stops) g.addColorStop(Math.min(1, Math.max(0, s.o)), s.c); return g; };
export const linearFill = c => x0 => y0 => x1 => y1 => stops => () => { c.fillStyle = grad(c.createLinearGradient(x0, y0, x1, y1), stops); };
export const radialFill = c => x0 => y0 => r0 => x1 => y1 => r1 => stops => () => { c.fillStyle = grad(c.createRadialGradient(x0, y0, r0, x1, y1, r1), stops); };
export const font = c => f => () => { c.font = f; c.textAlign = "center"; };
export const fillText = c => s => x => y => () => c.fillText(s, x, y);
export const strokeText = c => s => x => y => () => c.strokeText(s, x, y);

// Paint once into an off-screen canvas per key, then blit.
const cache = {};
export const cached = key => w => h => paint => c => () => {
  let k = key + ":" + w + "x" + h, cv = cache[k];
  if (!cv) {
    cv = document.createElement("canvas"); cv.width = w; cv.height = h;
    paint(cv.getContext("2d"))();
    cache[k] = cv;
  }
  c.drawImage(cv, 0, 0);
};
