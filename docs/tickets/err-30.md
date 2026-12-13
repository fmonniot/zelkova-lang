# ERR-30 · An exposed name that two imports both brought in is reported with no "imported from" note

**Sizing:** small. One error variant's payload and the three places that read it. It grows
only if the wording for a long candidate list needs a rule of its own.

**Location:** `crates/zelkova-compiler/src/canonical/mod.rs` — `Error::ExportNotFound`, whose
third field is an `Option<ModuleName>`; `imported_value_module`, which answers `None` for
`ValueType::Foreigns`; the `ExportNotFound` arms of `PhaseError::message`, `labels` and
`notes`. `crates/zelkova-compiler/tests/canonical.rs` —
`exposing_a_name_no_one_module_brought_in_has_no_note`.

**Problem:** `ERR-24` gave `exposing (name)` of an imported name a note
saying which module the name came from. That note names one module, so a *value* that two
imports both bring in (`ValueType::Foreigns`) still gets none. The label reads "not declared
anywhere in this module" beside two `import` lines that name the value, which is the symptom
`ERR-24` set out to remove:

```
module Facade exposing (label)

import Widget exposing (label)
import Gadget exposing (label)
```

`ValueType::Foreigns` already holds every candidate module, so the information is in hand at
the raise site; it is the payload that cannot carry it. The test named above pins today's
no-note behaviour and says why in its doc comment.

**Approach:** widen the payload to a list of modules (empty where no import brought the name
in) and have `notes()` say "imported from `Widget` and `Gadget`" for more than one. The
ticket does not choose the list's type or the wording for three or more modules; both are
diagnostic wording, not language behaviour. The type, class and operator raise sites each pass
a list of one or none.

**Acceptance:** `exposing_a_name_no_one_module_brought_in_has_no_note` is renamed and flipped in
`crates/zelkova-compiler/tests/canonical.rs`: its ambiguous half asserts the full `notes()`
string naming both `Widget` and `Gadget`, seen red when `imported_value_module` returns an
empty list for `Foreigns`; its undeclared half still asserts no note. The test
`exposing_an_imported_name_says_where_it_came_from` still passes unchanged in what it asserts.
`cargo test --workspace` is green.

**Found:** reviewing PR #394 (`ERR-24`). Left unfixed there because it needs a payload shape
that PR's single-module decision list did not make.
