const KEY = "triggerfish.geode.synths";

export const loadImpl = () => {
  try {
    const raw = window.localStorage.getItem(KEY);
    const xs = raw ? JSON.parse(raw) : null;
    // a synth stored before Cenote has no modulation: say so as null, which
    // PureScript reads as nothing patched
    return Array.isArray(xs) ? xs.map((x) => ({
      ...x, mod: x.mod ?? null, preset: x.preset ?? null, tween: x.tween ?? null,
      parts: Array.isArray(x.parts) ? x.parts.map(nullsOf) : [],
    })) : null;
  } catch (_) {
    return null;
  }
};

// a part's engine is absent from parts stored before mixed-parts: null,
// which PureScript reads as Obsidian
const nullsOf = (p) => ({ engine: p.engine ?? null, patch: p.patch ?? {}, mod: p.mod ?? null, preset: p.preset ?? null, tween: p.tween ?? null });

// a part stores as a synth does: no key for what is unset
const keysOf = ({ mod, preset, tween, ...rest }) => ({
  ...rest,
  ...(mod === null ? {} : { mod }),
  ...(preset === null ? {} : { preset }),
  ...(tween === null ? {} : { tween }),
});

export const saveImpl = (xs) => () => {
  // a synth with no modulation stores without the key, as before Cenote
  // and one with no preset without that key
  // and a synth with no parts (all but a parts synth) without that key
  const out = xs.map(({ parts, ...rest }) => ({
    ...keysOf(rest),
    ...(parts.length === 0 ? {} : { parts: parts.map(keysOf) }),
  }));
  try { window.localStorage.setItem(KEY, JSON.stringify(out)); } catch (_) { /* full or blocked */ }
};

export const onChange = (k) => () => {
  window.addEventListener("storage", (e) => { if (e.key === KEY) k(); });
};
