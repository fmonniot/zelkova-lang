// Every argument `mark` was called with since the last `marksOf`, which
// tests/js/CombineRestChecks.mjs alone reads.
const marked = [];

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
