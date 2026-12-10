# An exhaustiveness error inside a `package=` group

`Widget` fails the exhaustiveness check and `Main` imports it. `Main` still resolves
everything it imports and covers every `case` it has, so it stays green.

```zel expect=exhaustiveness-error package=fixture
module Widget exposing (Flag(..), ignore)

type Flag
  = On
  | Off

ignore : Flag -> Flag
ignore flag =
  case flag of
    On ->
      Off
```

```zel expect=ok package=fixture
module Main exposing (x)

import Widget

x : Widget.Flag
x = Widget.On
```
