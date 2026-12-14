const KEY = "triggerfish.geode.presets";

export const loadImpl = () => {
  try {
    const raw = window.localStorage.getItem(KEY);
    const xs = raw ? JSON.parse(raw) : null;
    // a preset stored before tweening has no `tween`: read it as none
    return Array.isArray(xs) ? xs.map((x) => ({ ...x, tween: x.tween ?? null })) : null;
  } catch (_) {
    return null;
  }
};

export const saveImpl = (xs) => () => {
  // one that does not tween stores without the key, as before
  const out = xs.map(({ tween, ...rest }) => (tween === null ? rest : { ...rest, tween }));
  try { window.localStorage.setItem(KEY, JSON.stringify(out)); } catch (_) { /* full or blocked */ }
};

export const onChange = (k) => () => {
  window.addEventListener("storage", (e) => { if (e.key === KEY) k(); });
};
