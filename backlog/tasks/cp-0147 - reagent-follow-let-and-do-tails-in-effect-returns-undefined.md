---
id: CP-0147
title: "reagent: follow let and do tails in effect-returns-undefined"
status: Idea
assignee: []
created_date: "2026-12-14T15:00:00Z"
labels:
  - reagent
dependencies: []
priority: medium
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

`effect-returns-undefined` checks only an anonymous `(fn [] …)` or `#(do …)` setup whose own last form is
`js/undefined`. Common shapes pass:

```clojure
;; not flagged: the setup binds a value first
(hooks/use-effect
 (fn []
   (let [el (.-current gauge-ref)]
     (.focus el)
     js/undefined))
 [shown?])

;; not flagged: a named setup
(hooks/use-effect (fn focus-gauge [] (.focus el) js/undefined) [shown?])
```

A `let` tail is the most common of these, because an effect often reads a ref or a subscription first.

### Fix

Follow the result position of the setup body into `let`, `let*`, `do`, `when`, `when-let`, `when-some`, `if-let` and
`if-some` bodies, and `if` with both branches, and report a `js/undefined` there. The fix stays "replace `js/undefined`
with `nil`": `nil` is not a function, so Reagent still sees no cleanup, whatever the forms before it return.

Report a named single-arity setup when its name does not appear in its body; skip it when the body refers to the name,
because then another caller can observe the return value.

Keep the current skips: multi-arity fns, a condition map, member positions, threads, rebinding forms and reader
conditionals. A head that resolves to something other than the core macro is not followed.

### Tests

One test per followed form, flagged and left alone; a named setup with and without a reference to its name; the fix
example runs as a test.

<!-- SECTION:DESCRIPTION:END -->

## Definition of Done

<!-- DOD:BEGIN -->

- [ ] #1 After merge, delete the branch locally and on GitHub, and remove its worktree when the work used one

<!-- DOD:END -->
