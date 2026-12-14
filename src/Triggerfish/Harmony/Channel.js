// Vetula's harmony between the pages of one browser (Channel.purs).
const NAME = "triggerfish.vetula.harmony";
let channel = null;
let last = null;
let answering = false;

const open = () => {
  if (!channel && typeof BroadcastChannel !== "undefined") channel = new BroadcastChannel(NAME);
  return channel;
};

export const post = (heard) => () => {
  const ch = open();
  if (!ch) return;
  const msg = { kind: "harmony", key: String(heard.key), chord: Array.from(heard.chord) };
  const text = JSON.stringify(msg);
  // Vetula answers a page that asks with what it last said
  if (!answering) {
    answering = true;
    ch.addEventListener("message", (e) => {
      if (e.data && e.data.kind === "ask" && last) ch.postMessage(JSON.parse(last));
    });
  }
  if (text === last) return;
  last = text;
  ch.postMessage(msg);
};

export const listen = (k) => () => {
  const ch = open();
  if (!ch) return;
  ch.addEventListener("message", (e) => {
    const d = e.data || {};
    if (d.kind !== "harmony" || typeof d.key !== "string" || !Array.isArray(d.chord)) return;
    k({ key: d.key, chord: d.chord.filter((n) => Number.isInteger(n)) })();
  });
};

export const ask = () => {
  const ch = open();
  if (ch) ch.postMessage({ kind: "ask" });
};

const KEY = (page) => "triggerfish." + page + ".followVetula";

export const loadFollowImpl = (page) => () => {
  try { return window.localStorage.getItem(KEY(page)) || "off"; } catch (_) { return "off"; }
};

export const saveFollowImpl = (page) => (v) => () => {
  try { window.localStorage.setItem(KEY(page), v); } catch (_) { /* blocked */ }
};
