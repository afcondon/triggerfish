const KEY = "triggerfish.geode.presets";

export const loadImpl = () => {
  try {
    const raw = window.localStorage.getItem(KEY);
    const xs = raw ? JSON.parse(raw) : null;
    return Array.isArray(xs) ? xs : null;
  } catch (_) {
    return null;
  }
};

export const saveImpl = (xs) => () => {
  try { window.localStorage.setItem(KEY, JSON.stringify(xs)); } catch (_) { /* full or blocked */ }
};

export const onChange = (k) => () => {
  window.addEventListener("storage", (e) => { if (e.key === KEY) k(); });
};
