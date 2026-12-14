// Triggerfish.Web — whether this page is the web build (trigger-fish.app).
//
// Declared, not inferred: `make static` writes `window.TRIGGERFISH_WEB = true`
// into the page's head, before the bundle, and nothing else sets it. The same
// bundle runs on the rig (localhost:3023), where the flag is absent.
export const onTheWeb =
  typeof window !== "undefined" && window.TRIGGERFISH_WEB === true;
