// Every argument `mark` was called with, in order, since the last `marksOf`. Both exports below
// are read by tests/js/LetChecks.mjs alone.
export const marked = [];

export function mark(n) {
  marked.push(n);
  return n;
}

// The marks that calling `run` makes.
export function marksOf(run) {
  marked.length = 0;
  run();
  return [...marked];
}
