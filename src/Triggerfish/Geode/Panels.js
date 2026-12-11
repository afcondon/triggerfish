// The firmware table from geode-web's distribution, normalised so every
// param has every field (geode-web's helpers leave some out).
export const loadImpl = () =>
  import(/* @vite-ignore */ new URL("/geode/firmwares.js", window.location.href).href).then(({ firmwares }) => {
    const out = {};
    for (const [key, fw] of Object.entries(firmwares)) {
      out[key] = (fw.params || []).map((p) => ({
        name: String(p.name),
        label: String(p.label || p.name),
        kind: String(p.kind || "knob"),
        min: typeof p.min === "number" ? p.min : 0,
        max: typeof p.max === "number" ? p.max : (p.kind === "choice" ? Math.max(0, (p.options || []).length - 1) : 1),
        step: typeof p.step === "number" ? p.step : (p.kind === "knob" ? 0.001 : 1),
        options: Array.isArray(p.options) ? p.options.map(String) : [],
        panel: p.panel !== false,
      }));
    }
    return out;
  });
