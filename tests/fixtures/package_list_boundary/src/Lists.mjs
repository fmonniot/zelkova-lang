// The companion behind `Lists`. `seen` holds the last argument a call was handed, and `answer`
// is what the next call returns, given that argument: the check sets it, and what it is handed
// goes back when it does not.
export const state = { seen: undefined, answer: (value) => value };

const answers = (value) => {
  state.seen = value;
  return state.answer(value);
};

export {
  answers as ints,
  answers as units,
  answers as nested,
  answers as pairs,
  answers as inTuple,
  answers as inRecord,
  answers as inMaybe,
  answers as inResult,
  answers as bag,
  answers as spine,
  answers as tree,
  answers as inPair,
  answers as mixed,
  answers as nest,
  answers as own,
  answers as tag,
  answers as plainPair,
  answers as chain,
  answers as strand,
  answers as perm,
  answers as consume,
  answers as soon,
};

export const count = (from, items) => BigInt(items.length) + from;

export const fixed = [1n, 2n, 3n];

export const doubled = (items) => items.map((item) => item * 2n);

export async function later(items) {
  return answers(items);
}

export async function waiting() {
  return { items: [4n, 5n] };
}

export const badly = () => [1n, "two"];
