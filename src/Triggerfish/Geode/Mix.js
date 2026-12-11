// Triggerfish.Geode.Mix — the Geode synths' mix: its store, its nodes, its meters.
const KEY = "triggerfish.geode.mix";
const METERS = "triggerfish.geode.meters";

// ── the store ────────────────────────────────────────────────────────────────

const num = (x, d) => (typeof x === "number" && isFinite(x) ? x : d);

export const loadImpl = () => {
  try {
    const raw = JSON.parse(window.localStorage.getItem(KEY) || "null") || {};
    const strips = {};
    for (const [name, s] of Object.entries(raw.strips || {})) {
      if (s && typeof s === "object") strips[name] = { levelDb: num(s.levelDb, 0), mute: s.mute === true };
    }
    return { masterDb: num(raw.masterDb, 0), limiter: raw.limiter !== false, strips };
  } catch (_) {
    return { masterDb: 0, limiter: true, strips: {} };
  }
};

export const saveImpl = (mix) => () => {
  try { window.localStorage.setItem(KEY, JSON.stringify(mix)); } catch (_) { /* full or blocked */ }
};

export const onChange = (k) => () => {
  window.addEventListener("storage", (e) => { if (e.key === KEY) k(); });
};

// ── the nodes ────────────────────────────────────────────────────────────────
//
// synth bus (gain) ─┬─► master (gain) ─► compressor ─► soft clip ─► analyser ─► speakers
//    analyser ◄─────┘
//
// The limiter is the compressor and the soft clip together: the browser's
// compressor is not a brick wall (its attack lets a transient through), so
// what passes it is rounded off by a tanh curve rather than clipped. Off, the
// master goes straight to the analyser. Each bus has an analyser on a side
// branch, for its meter; the master's sits last, so it shows what reaches the
// speakers.

export const masterImpl = (ctx) => () => {
  const input = ctx.createGain();
  const limiter = ctx.createDynamicsCompressor();
  // as near a brick wall as the browser's compressor goes
  limiter.threshold.value = -6;
  limiter.knee.value = 0;
  limiter.ratio.value = 20;
  limiter.attack.value = 0.001;
  limiter.release.value = 0.2;
  const clip = ctx.createWaveShaper();
  const n = 4097, curve = new Float32Array(n);
  for (let i = 0; i < n; i++) curve[i] = Math.tanh((i / (n - 1)) * 4 - 2);  // input −2..2
  clip.curve = curve;
  clip.oversample = "4x";
  const analyser = ctx.createAnalyser();
  analyser.fftSize = 2048;
  input.connect(limiter);
  limiter.connect(clip);
  clip.connect(analyser);
  analyser.connect(ctx.destination);
  const master = { ctx, input, limiter, analyser, limited: true, buses: new Map(), timer: null, lastLoud: false };
  return master;
};

export const setLimiterImpl = (master) => (on) => () => {
  if (master.limited === on) return;
  master.input.disconnect();
  master.input.connect(on ? master.limiter : master.analyser);
  master.limited = on;
};

// 5 ms: quick enough that a mute is a mute, slow enough not to click
const glide = (param, value, ctx) => param.setTargetAtTime(value, ctx.currentTime, 0.005);

export const setMasterGainImpl = (master) => (g) => () => glide(master.input.gain, g, master.ctx);

export const busImpl = (master) => (name) => () => {
  let bus = master.buses.get(name);
  if (!bus) {
    const gain = master.ctx.createGain();
    const analyser = master.ctx.createAnalyser();
    analyser.fftSize = 2048;
    gain.connect(master.input);
    gain.connect(analyser);
    bus = { gain, analyser };
    master.buses.set(name, bus);
  }
  return bus;
};

export const setBusGainImpl = (master) => (bus) => (g) => () => glide(bus.gain.gain, g, master.ctx);

// geode-web's INTERFACE.md: `i.node` is an ordinary AudioNode, two channels out
export const connectImpl = (instrument) => (bus) => () => { instrument.node.connect(bus.gain); };

// ── the meters ───────────────────────────────────────────────────────────────

const buf = new Float32Array(2048);
const peakOf = (analyser) => {
  analyser.getFloatTimeDomainData(buf);
  let p = 0;
  for (let i = 0; i < buf.length; i++) { const a = Math.abs(buf[i]); if (a > p) p = a; }
  return p;
};

let channel = null;
const page = () => window.location.pathname.replace(/^\//, "").replace(/\.html$/, "") || "page";

// Ten times a second, while anything sounds (and once more when it stops), the
// page says how loud each synth and the master are, for the Dashboard's mixer.
export const startMetersImpl = (master) => () => {
  if (master.timer !== null) return;
  if (!channel && typeof BroadcastChannel !== "undefined") channel = new BroadcastChannel(METERS);
  master.timer = setInterval(() => {
    if (!channel) return;
    const synths = {};
    let loud = false;
    for (const [name, bus] of master.buses) {
      const p = peakOf(bus.analyser);
      synths[name] = p;
      if (p > 1e-4) loud = true;
    }
    const out = peakOf(master.analyser);
    if (out > 1e-4) loud = true;
    if (loud || master.lastLoud) {
      channel.postMessage({ page: page(), synths, master: out, reduction: master.limited ? master.limiter.reduction : 0 });
    }
    master.lastLoud = loud;
  }, 100);
};

// For the mixer: every frame a page sends. Returns the unsubscribe.
export const onMetersImpl = (k) => () => {
  if (typeof BroadcastChannel === "undefined") return () => {};
  const ch = new BroadcastChannel(METERS);
  ch.onmessage = (e) => {
    const d = e.data || {};
    const synths = Object.entries(d.synths || {}).map(([name, peak]) => ({ name, peak: num(peak, 0) }));
    k({ page: String(d.page || "page"), synths, master: num(d.master, 0), reduction: num(d.reduction, 0) })();
  };
  return () => ch.close();
};
