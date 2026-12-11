---
id: CP-0143
title: "reagent: keep an empty fragment props map that holds children in place"
status: Idea
assignee: []
created_date: "2026-12-11T12:00:00Z"
labels:
  - reagent
dependencies: []
priority: high
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

`empty-fragment-props` flags every empty `{}` on a fragment, whatever follows it, and its fix drops the `{}`. When the
first child may be `nil`, that fix changes behavior. Reagent reads a fragment's second item as its props when it is a
map or `nil`, and its children then start after it. Without the `{}`, a `nil` first child is read as props and every
later child moves one place forward. React matches children without keys by position, so it unmounts and mounts them
again whenever the first child switches between `nil` and a value, and they lose their state:

```clojure
;; flagged today, and the suggested fix remounts progress-bar whenever stage-note changes between nil and a value
(defn transfer-status [stage-note]
  [:<> {}
   stage-note
   [progress-bar]])
```

The rule's docs show a value as the first child as one of the cases to fix, and say code should not depend on the `{}`
keeping children in place.

### Fix

Flag an empty `{}` only when the first child cannot be `nil`: a vector, string, number or keyword literal. Leave it
alone when the first child is a `when`, an `if` without an else, a symbol, a call, a deref or anything else that may be
`nil`.

Update the rule docs: move the example with a value as the first child to the left-alone list with the reason, and
replace the "Why" text that says code should not depend on it.

Baseline identities of the findings that stay must not change; findings that go away drop out of a baseline on its next
write, as fixed.

<!-- SECTION:DESCRIPTION:END -->

## Definition of Done

<!-- DOD:BEGIN -->

- [ ] #1 After merge, delete the branch locally and on GitHub, and remove its worktree when the work used one

<!-- DOD:END -->
