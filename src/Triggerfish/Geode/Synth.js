const KEY = "triggerfish.geode.synths";

export const loadImpl = () => {
  try {
    const raw = window.localStorage.getItem(KEY);
    const xs = raw ? JSON.parse(raw) : null;
    // a synth stored before Cenote has no modulation: say so as null, which
    // PureScript reads as nothing patched
    return Array.isArray(xs) ? xs.map((x) => ({ ...x, mod: x.mod ?? null, preset: x.preset ?? null })) : null;
  } catch (_) {
    return null;
  }
};

export const saveImpl = (xs) => () => {
  // a synth with no modulation stores without the key, as before Cenote
  // and one with no preset without that key
  const out = xs.map(({ mod, preset, ...rest }) => ({
    ...rest,
    ...(mod === null ? {} : { mod }),
    ...(preset === null ? {} : { preset }),
  }));
  try { window.localStorage.setItem(KEY, JSON.stringify(out)); } catch (_) { /* full or blocked */ }
};

export const onChange = (k) => () => {
  window.addEventListener("storage", (e) => { if (e.key === KEY) k(); });
};
