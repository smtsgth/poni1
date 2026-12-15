// Web Audio bindings: sound effects, sampled instruments and synthesized drums.
let ac = null, sfx = null, out = null, vol = 0.6, noise = null;
const sf = {}, loading = {};
const REL = { marimba: .15, glockenspiel: .5, flute: .12, vibraphone: .6, music_box: .6, steel_drums: .25, trumpet: .1, pizzicato_strings: .12, electric_piano_1: .35, acoustic_guitar_nylon: .3, string_ensemble_1: .5, acoustic_bass: .08, slap_bass_1: .06 };
const LV = { marimba: .9, glockenspiel: .35, flute: .75, vibraphone: .7, music_box: .55, steel_drums: .75, trumpet: .55, pizzicato_strings: .6, electric_piano_1: .5, acoustic_guitar_nylon: .6, string_ensemble_1: .3, acoustic_bass: 1, slap_bass_1: .75 };

export const init = () => {
  try {
    if (!ac) {
      ac = new (window.AudioContext || window.webkitAudioContext)();
      sfx = ac.createGain(); sfx.connect(ac.destination);
      out = ac.createGain(); out.gain.value = vol;
      const comp = ac.createDynamicsCompressor(); comp.threshold.value = -16; comp.ratio.value = 4;
      out.connect(comp).connect(ac.destination);
    }
    ac.resume();
  } catch (e) { }
};
export const ready = () => !!ac;
export const now = () => ac ? ac.currentTime : 0;
export const suspend = () => { try { ac && ac.suspend(); } catch (e) { } };
export const resume = () => { try { ac && ac.resume(); } catch (e) { } };
export const setVolume = v => () => { vol = v; if (out) out.gain.value = v; };

export const tone = f => d => type => v => slide => () => {
  if (!ac) return;
  const o = ac.createOscillator(), g = ac.createGain(), t = ac.currentTime;
  o.type = type; o.frequency.setValueAtTime(f, t);
  if (slide > 0) o.frequency.exponentialRampToValueAtTime(f * slide, t + d);
  g.gain.setValueAtTime(v, t); g.gain.exponentialRampToValueAtTime(.001, t + d);
  o.connect(g).connect(sfx); o.start(t); o.stop(t + d + .02);
};

const loadScript = src => new Promise((res, rej) => { const e = document.createElement("script"); e.src = src; e.onload = res; e.onerror = rej; document.head.appendChild(e); });
const b64 = s => { const bin = atob(s), u = new Uint8Array(bin.length); for (let i = 0; i < bin.length; i++) u[i] = bin.charCodeAt(i); return u.buffer; };
const loadInst = name => {
  if (!loading[name]) loading[name] = (async () => {
    if (!(window.JELLY_SF && window.JELLY_SF[name])) await loadScript("sounds/" + name + ".js");
    const raw = window.JELLY_SF[name], o = { notes: [], buf: {} };
    await Promise.all(Object.keys(raw).map(async k => { o.buf[k] = await ac.decodeAudioData(b64(raw[k])); o.notes.push(+k); }));
    o.notes.sort((a, b) => a - b); delete window.JELLY_SF[name]; sf[name] = o; return o;
  })();
  return loading[name];
};
export const loadInsts = names => ok => bad => () => {
  if (!ac) { bad(); return; }
  Promise.all(names.map(loadInst)).then(() => ok(), () => bad());
};

export const note = name => m => t => dur => vel => pan => () => {
  const o = sf[name]; if (!ac || !o || !o.notes.length) return;
  let b = o.notes[0]; for (const n of o.notes) if (Math.abs(n - m) < Math.abs(b - m)) b = n;
  const src = ac.createBufferSource(); src.buffer = o.buf[b]; src.playbackRate.value = 2 ** ((m - b) / 12);
  const g = ac.createGain(), rel = REL[name] || .15, lv = vel * (LV[name] || 1);
  g.gain.setValueAtTime(lv, t); g.gain.setValueAtTime(lv, t + dur); g.gain.linearRampToValueAtTime(0, t + dur + rel);
  let n = src.connect(g);
  if (pan && ac.createStereoPanner) { const p = ac.createStereoPanner(); p.pan.value = pan; n = n.connect(p); }
  n.connect(out); src.start(t); src.stop(t + dur + rel + .05);
};

export const drum = type => t => v => () => {
  if (!ac) return;
  if (type === "k") {
    const o = ac.createOscillator(), g = ac.createGain();
    o.frequency.setValueAtTime(140, t); o.frequency.exponentialRampToValueAtTime(42, t + .13);
    g.gain.setValueAtTime(v * .9, t); g.gain.exponentialRampToValueAtTime(.001, t + .3);
    o.connect(g).connect(out); o.start(t); o.stop(t + .32); return;
  }
  if (!noise) { noise = ac.createBuffer(1, ac.sampleRate * .4, ac.sampleRate); const d = noise.getChannelData(0); for (let i = 0; i < d.length; i++) d[i] = Math.random() * 2 - 1; }
  const s = ac.createBufferSource(), f = ac.createBiquadFilter(), g = ac.createGain(), sn = type === "s";
  s.buffer = noise; f.type = "highpass"; f.frequency.value = sn ? 1200 : 7000;
  const d = sn ? .16 : .045; g.gain.setValueAtTime(v * (sn ? .4 : .13), t); g.gain.exponentialRampToValueAtTime(.001, t + d);
  s.connect(f).connect(g).connect(out); s.start(t); s.stop(t + d + .02);
  if (sn) { const o = ac.createOscillator(), g2 = ac.createGain(); o.type = "triangle"; o.frequency.value = 190; g2.gain.setValueAtTime(v * .25, t); g2.gain.exponentialRampToValueAtTime(.001, t + .08); o.connect(g2).connect(out); o.start(t); o.stop(t + .1); }
};
