// Triggerfish.Geode.Mix — the Geode synths' mix: its store, its nodes, its meters.
const KEY = "triggerfish.geode.mix";
const METERS = "triggerfish.geode.meters";

// ── the store ────────────────────────────────────────────────────────────────

const num = (x, d) => (typeof x === "number" && isFinite(x) ? x : d);

// A return as stored: its level, its mute, its effect ("plain" for the
// browser's own), and each Geode effect's patch. `geode` and `params` are
// the form before the choice of effect, read by Mix.purs as the bus's first.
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
    effect: typeof o.effect === "string" ? o.effect : null,
    geode: o.geode !== false,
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
// every send into it and mixes the sum down to (L + R) / 2. Its effect is a
// node pair (input, output) that returns wet only, in stereo: the browser's
// own (`plain`), or the Geode firmware attached to it, whose one AudioNode is
// both. `useEffect` swaps one for the other between the sum and the return.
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
  for (const [key, plain] of [["reverb", plainReverb(ctx)], ["delay", plainDelay(ctx)]]) {
    const sum = new GainNode(ctx, { channelCount: 1, channelCountMode: "explicit", channelInterpretation: "speakers" });
    const gain = ctx.createGain();
    const meter = ctx.createAnalyser();
    meter.fftSize = 2048;
    sum.connect(plain.input);
    plain.output.connect(gain);
    gain.connect(input);
    gain.connect(meter);
    returns[key] = { sum, plain, geodes: {}, current: plain, gain, analyser: meter };
  }
  const master = { ctx, input, limiter, analyser, limited: true, buses: new Map(), returns, timer: null, lastLoud: false };
  return master;
};

// The browser's own reverb: a convolver on 2.4 s of decaying noise, its two
// channels independent, so a mono send comes back wide.
const plainReverb = (ctx) => {
  const rate = ctx.sampleRate, seconds = 2.4, n = Math.floor(rate * seconds);
  const ir = ctx.createBuffer(2, n, rate);
  for (let c = 0; c < 2; c++) {
    const d = ir.getChannelData(c);
    // 60 dB down at `seconds`; the first 8 ms left empty, a little predelay
    const pre = Math.floor(rate * 0.008);
    for (let i = pre; i < n; i++) d[i] = (Math.random() * 2 - 1) * Math.exp(-6.9 * (i / rate) / seconds);
  }
  const node = new ConvolverNode(ctx, { buffer: ir });
  return { input: node, output: node };
};

// The browser's own delay: 375 ms, its repeats fed back at 0.4 through a
// 3.5 kHz low-pass, so each comes back darker. Wet only, mono to both sides.
const plainDelay = (ctx) => {
  const input = ctx.createGain();
  const delay = new DelayNode(ctx, { maxDelayTime: 2, delayTime: 0.375 });
  const tone = new BiquadFilterNode(ctx, { type: "lowpass", frequency: 3500 });
  const feedback = new GainNode(ctx, { gain: 0.4 });
  const output = new GainNode(ctx, { channelCount: 2, channelCountMode: "explicit" });
  input.connect(delay);
  delay.connect(tone);
  tone.connect(feedback);
  feedback.connect(delay);
  tone.connect(output);
  return { input, output };
};

export const setReturnGainImpl = (master) => (key) => (g) => () => glide(master.returns[key].gain.gain, g, master.ctx);

// A Geode effect loaded for a bus, by its name: kept, to be put in place by
// useEffect. Its starting values are kept, so a param taken out of the patch
// can go back.
export const attachEffectImpl = (master) => (key) => (name) => (instrument) => () => {
  const initial = {};
  for (const p of instrument.firmware.params) initial[p.name] = instrument.get(p.name);
  master.returns[key].geodes[name] = { input: instrument.node, output: instrument.node, instrument, initial };
  if (master.tempo !== undefined && "tempo" in initial) instrument.set("tempo", master.tempo);
};

// The patch onto a bus's attached Geode effect; what it leaves out, back to
// the starting value. Only what differs from the value last sent is sent.
export const applyEffectParamsImpl = (master) => (key) => (name) => (hostOwned) => (params) => () => {
  const g = master.returns[key].geodes[name];
  if (!g) return;
  for (const [name, start] of Object.entries(g.initial)) {
    if (hostOwned.includes(name)) continue;
    const v = Object.prototype.hasOwnProperty.call(params, name) ? params[name] : start;
    if (g.instrument.get(name) !== v) g.instrument.set(name, v);
  }
};

export const setTempoImpl = (master) => (bpm) => () => {
  master.tempo = bpm;
  for (const r of Object.values(master.returns)) {
    for (const g of Object.values(r.geodes)) {
      if ("tempo" in g.initial && g.instrument.get("tempo") !== bpm) g.instrument.set("tempo", bpm);
    }
  }
};

// Put the named Geode effect (when attached) or, for "", the plain one
// between the bus's sum and its return. Answers whether the named one is in
// place.
export const useEffectImpl = (master) => (key) => (name) => () => {
  const r = master.returns[key];
  const g = name ? r.geodes[name] : undefined;
  const want = g || r.plain;
  if (r.current !== want) {
    r.sum.disconnect(r.current.input);
    r.current.output.disconnect(r.gain);
    r.sum.connect(want.input);
    want.output.connect(r.gain);
    r.current = want;
  }
  return g !== undefined;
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
