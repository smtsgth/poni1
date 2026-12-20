// The browser calls the PureScript libraries do not cover.
export const toDataURL = (cv) => () => cv.toDataURL("image/jpeg", 0.85);
export const gamepads = () => { try { return Array.from(navigator.getGamepads ? navigator.getGamepads() : []); } catch (e) { return []; } };

// While practising, hold a Web Lock: browsers do not freeze a hidden tab that holds one,
// so the practice workers carry on when another tab is in front.
let release = null;
export const keepAwake = () => {
  if (release || !navigator.locks) return;
  navigator.locks.request("purujelly-practice", () => new Promise(done => { release = done; })).catch(() => {});
};
export const letSleep = () => { if (release) { release(); release = null; } };
