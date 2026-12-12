// A steady tick for scheduling modulation ahead of the audio clock. The
// timer may run late; the schedule does not, since it is stamped in
// AudioContext time and reaches ahead of the tick.
export const everyImpl = (ms) => (k) => () => { setInterval(() => k(), ms); };
