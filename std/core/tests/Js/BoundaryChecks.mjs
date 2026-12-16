// The companion of the test facade Js.BoundaryChecks (tests/Js/BoundaryChecks.zel), laid out as
// docs/spec/interop.md's "Testing a companion" describes. Each export returns the bare payload
// its signature names, and Js.BoundaryTests (tests/Js/BoundaryTests.zel) asserts what the
// wrapper around the call makes of it.
//
// A lone surrogate is half of no pair, and so a value of neither `Char` nor `String`
// (docs/spec/types.md#scalar-types); U+1F600 is one code point written as a pair, and is both.

export function loneSurrogateString() {
  return '\uD800';
}

export function loneSurrogateWithinString() {
  return 'a\uDC00b';
}

export function loneSurrogateChar() {
  return '\uD800';
}

export function pairedSurrogatesString() {
  return '\u{1F600}';
}

export function pairedSurrogatesChar() {
  return '\u{1F600}';
}
