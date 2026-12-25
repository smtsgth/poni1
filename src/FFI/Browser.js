// The browser calls the PureScript libraries do not cover.
export const toDataURL = (cv) => () => cv.toDataURL("image/jpeg", 0.85);
// A number that the stylesheet sets on the root as a custom property ("--side-w: 176px").
export const cssNumber = (name) => () => parseFloat(getComputedStyle(document.documentElement).getPropertyValue(name)) || 0;
export const gamepads = () => { try { return Array.from(navigator.getGamepads ? navigator.getGamepads() : []); } catch (e) { return []; } };

// While practising, hold a Web Lock: browsers do not freeze a hidden tab that holds one,
// so the practice workers carry on when another tab is in front.
let release = null;
export const keepAwake = () => {
  if (release || !navigator.locks) return;
  navigator.locks.request("purujelly-practice", () => new Promise(done => { release = done; })).catch(() => {});
};
export const letSleep = () => { if (release) { release(); release = null; } };

export const today = () => {
  const d = new Date(), two = n => String(n).padStart(2, '0');
  return `${d.getMonth() + 1}/${d.getDate()} ${two(d.getHours())}:${two(d.getMinutes())}`;
};
