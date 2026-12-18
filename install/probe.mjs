// Send one block to Architeuthis over its WebSocket and print the reply:
// the check that the engine is up and answering, without a browser.
//
//   node scripts/probe.mjs                 sends "hush" (harmless: silences all)
//   node scripts/probe.mjs 'tidal vetula $ play'   sends whatever you give it;
//                                                  a line of Tidal goes as `tidal <line>`
//
// Needs Node 22+ (global WebSocket).
const block = process.argv[2] ?? "hush";
const ws = new WebSocket("ws://localhost:3012/ws");
const give_up = setTimeout(() => {
  console.error("no reply from ws://localhost:3012/ws within 5 s");
  process.exit(1);
}, 5000);
ws.onerror = () => {
  console.error("could not connect to ws://localhost:3012/ws — is architeuthis up?");
  process.exit(1);
};
ws.onopen = () => ws.send(block);
ws.onmessage = (m) => {
  const text = String(m.data);
  if (text.startsWith("OK") || text.startsWith("ERR") || text.startsWith("Error")) {
    console.log(text);
    clearTimeout(give_up);
    ws.close();
    process.exit(text.startsWith("OK") ? 0 : 1);
  }
};
