// The browser calls the PureScript libraries do not cover.
// A canvas as the address of a picture, to be used in a style. JPEG, as a page-wide PNG would be
// several times larger.
export const toDataURL = quality => cv => () => cv.toDataURL("image/jpeg", quality);
// A number that the stylesheet sets on the root as a custom property ("--side-w: 176px").
export const cssNumber = (name) => () => parseFloat(getComputedStyle(document.documentElement).getPropertyValue(name)) || 0;
// The controllers that are connected, with null in the empty places. Some browsers refuse to say.
export const gamepads = () => { try { return Array.from(navigator.getGamepads ? navigator.getGamepads() : []); } catch (e) { return []; } };

// While practising, hold a Web Lock: browsers do not freeze a hidden tab that holds one,
// so the practice workers carry on when another tab is in front.
// `release` ends the lock; it is there while the lock is held.
let release = null;
export const keepAwake = () => {
  if (release || !navigator.locks) return;
  navigator.locks.request("neural-practice", () => new Promise(done => { release = done; })).catch(() => {});
};
// (nothing to do if none is held)
export const letSleep = () => { if (release) { release(); release = null; } };

// The date and time of a record, such as "12/27 09:05".
export const today = () => {
  const d = new Date(), two = n => String(n).padStart(2, '0');
  return `${d.getMonth() + 1}/${d.getDate()} ${two(d.getHours())}:${two(d.getMinutes())}`;
};

// How far a wheel event turned, in pixels: some browsers count in lines (1) or pages (2) instead,
// and `line` says how high a line is. (The web-uievents package misreads which it is.)
export const wheelPixels = line => e => e.deltaY * (e.deltaMode === 0 ? 1 : line);

// Start the page afresh.
export const reload = () => location.reload();

// Whether this page is inside a frame, whatever the origin of the frame above it. Reading the
// location of a top window of another origin throws; that counts as framed too.
export const framed = () => {
  try {
    void window.top.location.href;
    return window.top !== window.self;
  } catch (e) {
    return true;
  }
};

// Hide the whole page: a framed copy shows nothing.
export const hidePage = () => { document.documentElement.style.display = "none"; };
