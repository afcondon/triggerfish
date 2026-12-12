// Stamp each page's bundle address with a hash of the bundle:
//
//   <script src="odonus.js?v=dev">  →  <script src="odonus.js?v=3f9a0c12be">
//
// so a browser keeps an unchanged bundle cached and fetches a rebuilt one at
// its new address, behind any static server, including one that sends no
// caching headers at all (`python3 -m http.server`).
//
//   node scripts/stamp.mjs --root public public/*.html public/*/index.html
//   node scripts/stamp.mjs <site>/index.html      after a static-site bundle
//
// A `src="NAME.js?v=…"` is restamped when NAME.js sits beside the page, and a
// `src="/NAME.js?v=…"` when it sits in the --root (the server's root; the
// page's own directory without one). Anything else is left alone. The stamp
// is the first 10 hex digits of the bundle's SHA-256. Git never sees it: the `jsstamp` clean filter
// (.gitattributes, set up by `make`) commits every stamp as `v=dev`.
import { createHash } from "node:crypto";
import { existsSync, readFileSync, writeFileSync } from "node:fs";
import { dirname, join } from "node:path";

const stampOf = file =>
  createHash("sha256").update(readFileSync(file)).digest("hex").slice(0, 10);

const args = process.argv.slice(2);
const r = args.indexOf("--root");
const root = r >= 0 ? args.splice(r, 2)[1] : null;

let changed = 0;
for (const page of args) {
  const dir = dirname(page);
  const before = readFileSync(page, "utf8");
  const after = before.replace(/src="(\/?)([\w-]+)\.js\?v=[\w]*"/g, (whole, slash, name) => {
    const bundle = join(slash && root ? root : dir, `${name}.js`);
    return existsSync(bundle) ? `src="${slash}${name}.js?v=${stampOf(bundle)}"` : whole;
  });
  if (after !== before) {
    writeFileSync(page, after);
    changed++;
  }
}
console.log(`✓ stamped ${changed} page(s)`);
