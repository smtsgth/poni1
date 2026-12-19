// The browser calls the PureScript libraries do not cover.
export const toDataURL = (cv) => () => cv.toDataURL("image/jpeg", 0.85);
export const gamepads = () => { try { return Array.from(navigator.getGamepads ? navigator.getGamepads() : []); } catch (e) { return []; } };
