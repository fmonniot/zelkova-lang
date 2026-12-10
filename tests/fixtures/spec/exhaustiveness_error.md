# A block the exhaustiveness check rejects

`ignore` has no branch for `Off`. Nothing here is a parse, canonicalization or type
problem: the `case` is well-formed and every branch has the annotated type. Only the
exhaustiveness check can tell that `ignore Off` reaches no branch.

```zel expect=exhaustiveness-error
module Example exposing (Flag, ignore)

type Flag
  = On
  | Off

ignore : Flag -> Flag
ignore flag =
  case flag of
    On ->
      Off
```
