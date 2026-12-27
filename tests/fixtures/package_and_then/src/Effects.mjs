// The companion of `Effects.zel`. Each export records the number it was called with, so a
// check can read which effects have run, and in what order.

export const calls = [];

export function note(n) {
  calls.push(n);
  return n;
}

export function refuse(n) {
  calls.push(n);
  throw new Error(`refused ${n}`);
}

// Holds each `wait` until a check releases it, so that the check decides when it finishes.
export const held = [];

export function wait(n) {
  calls.push(n);
  return new Promise((resolve) => held.push(() => resolve(n)));
}
