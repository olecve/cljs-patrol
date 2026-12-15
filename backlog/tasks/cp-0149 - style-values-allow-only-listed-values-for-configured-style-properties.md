---
id: CP-0149
title: "style-values: allow only listed values for configured style properties"
status: Done
assignee: []
created_date: "2026-12-15T16:00:00Z"
labels:
  - style-values
dependencies: []
priority: medium
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

An app with design tokens for opacity or border radius has no way to make styles use them. A raw value passes, and so
does a token of another family:

```clojure
;; not flagged: a raw value that has a token
(defclass whisper-tone []
  {:opacity 0.5})

;; not flagged: a border width used as an opacity
(defclass memo-tone []
  {:opacity app.tokens/border-2})
```

### Fix

Implement [ADR 0019](../../docs/adr/0019-allow-listed-values-for-style-properties.md): an opt-in group `style-values`
with one rule, `unlisted-style-value`. Each config entry names properties and the values allowed for them: fully
qualified token symbols and a few raw values.

```clojure
{:style-values
 [{:properties #{:opacity}
   :allow #{0 1 app.tokens/opacity-20 app.tokens/opacity-50}
   :message "Use an app.tokens/opacity-* token."}]}
```

- The rule reads the literal style maps of top-level `defclass`, `defattrs`, `defglobal` and `defkeyframes` forms, as
  `style-blocks/style-maps` gives them, plus the result positions of `if`, `if-not`, `when`, `when-not`, `case` and
  `cond` whose head resolves to core and is written with its core name. The declaration head must resolve to
  `spade.core`.
- A raw value passes when its text is on the list. `1` allows `"1"` and not `1.0`, a keyword matches by name, and a
  trailing `!important` is removed first.
- A symbol written with a namespace, through a declared alias or a full dotted name, passes when its full name is on the
  list.
- A symbol without a namespace, a namespace part with no dot that is not a declared alias, `nil`, booleans, collections
  and other calls are left alone. So are Hiccup `:style` maps, `def` maps and maps inside calls such as `at-media`.
- `:properties`, `:allow` and `:message` are required. A malformed config stops the run with a message that names it.
- The baseline identity includes the selector path, built from selector heads only.
- Property keywords have no namespace.
- The release is a separate step after the merge, as for every rule.

### Implementation

- [x] Config validation and opt-in group registration
- [x] Literal style maps, core branch results and qualified token checks
- [x] Stable selector paths and baseline identity
- [x] Rule documentation and executable Appendix examples
- [x] Confirmation tests, fixture baseline flow, calibration and required checks
- [x] Mutation testing of the new namespace

### Tests

The tests that the Confirmation section of ADR 0019 lists. The rule doc examples run as tests.

<!-- SECTION:DESCRIPTION:END -->

## Definition of Done

<!-- DOD:BEGIN -->

- [x] #1 ADR 0019 status changes to Accepted, with an Outcome
- [ ] #2 After merge, delete the branch locally and on GitHub, and remove its worktree when the work used one

<!-- DOD:END -->
