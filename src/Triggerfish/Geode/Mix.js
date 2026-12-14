// Triggerfish.Geode.Mix — the Geode synths' mix: its store, its nodes, its meters.
const KEY = "triggerfish.geode.mix";
const METERS = "triggerfish.geode.meters";

// ── the store ────────────────────────────────────────────────────────────────

const num = (x, d) => (typeof x === "number" && isFinite(x) ? x : d);

// A return as stored: its level, its mute, and its effect's patch under the
// effect's key. `params` is the one patch of the form before 2026-12-12 (4).
const numbers = (o) => {
  const out = {};
  for (const [k, v] of Object.entries(o)) if (typeof v === "number" && isFinite(v)) out[k] = v;
  return out;
};
const returnOf = (r) => {
  const o = r && typeof r === "object" ? r : {};
  const obj = (x) => x && typeof x === "object";
  let patches = null;
  if (obj(o.patches)) {
    patches = {};
    for (const [k, p] of Object.entries(o.patches)) if (obj(p)) patches[k] = numbers(p);
  }
  return {
    levelDb: num(o.levelDb, 0), mute: o.mute === true,
    params: obj(o.params) ? numbers(o.params) : null,
    patches,
  };
};

// `off` is the faders' floor: a send stored as nothing is off.
export const loadImpl = (off) => () => {
  let raw = {};
  try { raw = JSON.parse(window.localStorage.getItem(KEY) || "null") || {}; } catch (_) { /* unreadable: defaults */ }
  const strips = {};
  for (const [name, s] of Object.entries(raw.strips || {})) {
    if (s && typeof s === "object") {
      const sends = s.sends && typeof s.sends === "object" ? s.sends : {};
      strips[name] = {
        levelDb: num(s.levelDb, 0), mute: s.mute === true,
        sends: { reverb: num(sends.reverb, off), delay: num(sends.delay, off) },
      };
    }
  }
  return {
    masterDb: num(raw.masterDb, 0), limiter: raw.limiter !== false, strips,
    reverb: returnOf(raw.reverb), delay: returnOf(raw.delay),
    delayToReverb: num(raw.delayToReverb, off),
  };
};

export const saveImpl = (mix) => () => {
  try { window.localStorage.setItem(KEY, JSON.stringify(mix)); } catch (_) { /* full or blocked */ }
};

export const onChange = (k) => () => {
  window.addEventListener("storage", (e) => { if (e.key === KEY) k(); });
};

// ── the nodes ────────────────────────────────────────────────────────────────
//
// synth bus (gain) ─┬──────────────────────────────────────────► master (gain) ─► compressor ─► soft clip ─► analyser ─► speakers
//    analyser ◄─────┤                                                  ▲
//                   └─► send (gain) ─► bus sum (mono) ─► effect ─► return (gain) ─┘
//                                                                    └─► analyser
//
// Two send buses, "reverb" and "delay". A bus's sum is mono: Web Audio adds
// every send into it and mixes the sum down to (L + R) / 2. Its effect, a
// Geode firmware (Celestine, Magnetite), returns wet only, in stereo; it goes
// between the sum and the return when it has loaded (`attachEffect`), and the
// bus is silent until then.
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
  const returns = {};
  for (const key of ["reverb", "delay"]) {
    const sum = new GainNode(ctx, { channelCount: 1, channelCountMode: "explicit", channelInterpretation: "speakers" });
    const gain = ctx.createGain();
    const meter = ctx.createAnalyser();
    meter.fftSize = 2048;
    gain.connect(input);
    gain.connect(meter);
    returns[key] = { sum, effect: null, gain, analyser: meter };
  }
  // the delay's return into the reverb, after its fader: echoes in the plate
  const delayToReverb = new GainNode(ctx, { gain: 0 });
  returns.delay.gain.connect(delayToReverb);
  delayToReverb.connect(returns.reverb.sum);
  const master = { ctx, input, limiter, analyser, limited: true, buses: new Map(), returns, delayToReverb, timer: null, lastLoud: false };
  return master;
};

export const setReturnGainImpl = (master) => (key) => (g) => () => glide(master.returns[key].gain.gain, g, master.ctx);

// A bus's effect, loaded: put between its sum and its return. Its starting
// values are kept, so a param taken out of the patch can go back.
export const attachEffectImpl = (master) => (key) => (instrument) => () => {
  const r = master.returns[key];
  if (r.effect) return;
  const initial = {};
  for (const p of instrument.firmware.params) initial[p.name] = instrument.get(p.name);
  r.effect = { instrument, initial };
  if (master.tempo !== undefined && "tempo" in initial) instrument.set("tempo", master.tempo);
  r.sum.connect(instrument.node);
  instrument.node.connect(r.gain);
};

export const hasEffectImpl = (master) => (key) => () => master.returns[key].effect !== null;

// The patch onto a bus's effect; what it leaves out, back to the starting
// value. Only what differs from the value last sent is sent.
export const applyEffectParamsImpl = (master) => (key) => (hostOwned) => (params) => () => {
  const g = master.returns[key].effect;
  if (!g) return;
  for (const [name, start] of Object.entries(g.initial)) {
    if (hostOwned.includes(name)) continue;
    const v = Object.prototype.hasOwnProperty.call(params, name) ? params[name] : start;
    if (g.instrument.get(name) !== v) g.instrument.set(name, v);
  }
};

export const setDelayToReverbImpl = (master) => (g) => () => glide(master.delayToReverb.gain, g, master.ctx);

export const setTempoImpl = (master) => (bpm) => () => {
  master.tempo = bpm;
  for (const r of Object.values(master.returns)) {
    const g = r.effect;
    if (g && "tempo" in g.initial && g.instrument.get("tempo") !== bpm) g.instrument.set("tempo", bpm);
  }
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
    // post-fader: the sends hang off the bus gain, so its mute mutes them
    const sends = {};
    for (const [key, r] of Object.entries(master.returns)) {
      const send = new GainNode(master.ctx, { gain: 0 });
      gain.connect(send);
      send.connect(r.sum);
      sends[key] = send;
    }
    bus = { gain, analyser, sends };
    master.buses.set(name, bus);
  }
  return bus;
};

export const setBusGainImpl = (master) => (bus) => (g) => () => glide(bus.gain.gain, g, master.ctx);

export const setSendGainImpl = (master) => (bus) => (key) => (g) => () => glide(bus.sends[key].gain, g, master.ctx);

// geode-web's INTERFACE.md: `i.node` is an ordinary AudioNode, two channels out
// Every output the module has: one for most firmwares, four for a kit, whose
// pads each choose one. All into the synth's one bus for now, so the whole
// kit is heard whichever outputs its pads are on.
// One output of a module into a bus: a parts synth's four, each its own
// strip, so each can have its own sends.
export const connectOutputImpl = (instrument) => (k) => (bus) => () => {
  if (k < instrument.node.numberOfOutputs) instrument.node.connect(bus.gain, k);
};

export const connectImpl = (instrument) => (bus) => () => {
  for (let k = 0; k < instrument.node.numberOfOutputs; k++) instrument.node.connect(bus.gain, k);
};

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
    const returns = {};
    for (const [key, r] of Object.entries(master.returns)) {
      const p = peakOf(r.analyser);
      returns[key] = p;
      if (p > 1e-4) loud = true;
    }
    const out = peakOf(master.analyser);
    if (out > 1e-4) loud = true;
    if (loud || master.lastLoud) {
      channel.postMessage({ page: page(), synths, returns, master: out, reduction: master.limited ? master.limiter.reduction : 0 });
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
    const peaks = (o) => Object.entries(o || {}).map(([name, peak]) => ({ name, peak: num(peak, 0) }));
    k({ page: String(d.page || "page"), synths: peaks(d.synths), returns: peaks(d.returns), master: num(d.master, 0), reduction: num(d.reduction, 0) })();
  };
  return () => ch.close();
};
