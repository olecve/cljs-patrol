---
id: CP-0149
title: "style-values: allow only listed values for configured style properties"
status: Idea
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
  {:opacity tokens/border-2})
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

- The rule reads the style maps of `defclass`, `defattrs`, `defglobal` and `defkeyframes`, and Hiccup `:style` maps,
  plus the result branches of `if`, `if-not`, `when`, `when-not`, `case` and `cond`.
- A raw value passes when it is on the list. A number matches its string form, a keyword matches by name, and a trailing
  ` !important` is ignored.
- A symbol resolves to its fully qualified name and passes when that name is on the list.
- A local binding, a symbol that does not resolve, and a call are left alone.
- A malformed config stops the run with a message that names it.

### Tests

The tests that the Confirmation section of ADR 0019 lists. The rule doc examples run as tests.

<!-- SECTION:DESCRIPTION:END -->

## Definition of Done

<!-- DOD:BEGIN -->

- [ ] #1 ADR 0019 status changes to Accepted, with an Outcome
- [ ] #2 After merge, delete the branch locally and on GitHub, and remove its worktree when the work used one

<!-- DOD:END -->
