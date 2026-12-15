// DOM, timing, storage and input bindings.
export const byId = id => () => document.getElementById(id);
export const setText = el => s => () => { el.textContent = s; };
export const setHTML = el => s => () => { el.innerHTML = s; };
export const setHidden = el => h => () => { el.hidden = h; };
export const isHidden = el => () => el.hidden;
export const setAttr = el => k => v => () => { el.setAttribute(k, v); };
export const setStyle = el => k => v => () => { el.style[k] = v; };
export const getValue = el => () => el.value;
export const setValue = el => v => () => { el.value = v; };
export const bodyClass = cls => on => () => document.body.classList.toggle(cls, on);
export const onClick = el => f => () => el.addEventListener("click", () => f());
export const onChange = el => f => () => el.addEventListener("change", () => f(el.value)());
export const onInput = el => f => () => el.addEventListener("input", () => f(el.value)());
// click on a descendant button carrying data-<key>
export const onClickData = el => key => f => () => el.addEventListener("click", e => {
  const b = e.target.closest("[data-" + key + "]"); if (b) f(b.dataset[key])();
});
// change on a descendant <select data-<key>>
export const onChangeData = el => key => f => () => el.addEventListener("change", e => {
  const s = e.target; if (s.dataset && s.dataset[key] !== undefined) f(s.dataset[key])(s.value)();
});
export const setSelectValue = host => key => k => v => () => {
  const s = host.querySelector("select[data-" + key + "=\"" + k + "\"]"); if (s) s.value = v;
};

export const makeBoard = host => () => {
  const el = document.createElement("div"); el.className = "pl";
  el.innerHTML = '<div class="ph"><b class="nm"></b><span class="sc">0</span></div><div class="gar"></div><div class="pb"><div class="well"><canvas class="cv"></canvas><div class="bov" hidden></div></div><canvas class="nx"></canvas></div>';
  host.appendChild(el);
  const q = s => el.querySelector(s);
  return { root: el, cv: q(".cv"), nx: q(".nx"), sc: q(".sc"), gar: q(".gar"), ov: q(".bov"), nm: q(".nm") };
};
export const canvasStyle = cv => w => h => () => { cv.style.width = w + "px"; cv.style.height = h + "px"; };
export const canvasSize = cv => w => h => () => { if (cv.width !== w) cv.width = w; if (cv.height !== h) cv.height = h; };

export const windowSize = () => ({ w: innerWidth, h: innerHeight, dpr: Math.min(2, devicePixelRatio || 1) });
export const onResize = f => () => addEventListener("resize", () => f());
export const animate = f => () => { const loop = t => { f(t)(); requestAnimationFrame(loop); }; requestAnimationFrame(loop); };
export const every = ms => f => () => { setInterval(() => f(), ms); };
export const after = ms => f => () => { setTimeout(() => f(), ms); };

export const storeGet = k => d => () => { try { const v = localStorage.getItem(k); return v === null ? d : v; } catch (e) { return d; } };
export const storeSet = k => v => () => { try { localStorage.setItem(k, v); } catch (e) { } };

export const onKeyDown = f => () => addEventListener("keydown", e => {
  const t = e.target.tagName; if (t === "SELECT" || t === "INPUT") return;
  if (f(e.code)(e.repeat)()) e.preventDefault();
});
export const onKeyUp = f => () => addEventListener("keyup", e => f(e.code)());

export const onHold = el => down => up => () => {
  el.addEventListener("pointerdown", e => { e.preventDefault(); down(); });
  for (const ev of ["pointerup", "pointerleave", "pointercancel"]) el.addEventListener(ev, () => up());
};
export const onPointerDown = el => f => () => el.addEventListener("pointerdown", e => { if (f()) e.preventDefault(); });

const none = { ok: false, l: false, r: false, d: false, h: false, rr: false, rl: false };
export const gamepad = i => () => {
  let p = null; try { p = navigator.getGamepads ? navigator.getGamepads()[i] : null; } catch (e) { }
  if (!p) return none;
  const bt = k => !!(p.buttons[k] && p.buttons[k].pressed), ax = p.axes || [];
  return { ok: true, l: bt(14) || ax[0] < -.5, r: bt(15) || ax[0] > .5, d: bt(13) || ax[1] > .5, h: bt(12) || bt(3), rr: bt(0), rl: bt(1) || bt(2) };
};
export const bodyAttr = k => v => () => { document.body.setAttribute(k, v); };
