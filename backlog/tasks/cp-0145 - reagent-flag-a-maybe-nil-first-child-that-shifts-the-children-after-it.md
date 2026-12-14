---
id: CP-0145
title: "reagent: flag a maybe-nil first child that shifts the children after it"
status: Idea
assignee: []
created_date: "2026-12-14T09:00:00Z"
labels:
  - reagent
dependencies:
  - CP-0143
priority: medium
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

Reagent reads the second item of a fragment or a native element as its props when it is a map or `nil`, and the children
start after it. So a first child that may be `nil`, with no props map before it, is read as props whenever it is `nil`,
and every later child moves one place. React matches children without keys by position, so the later children unmount
and mount again each time the first child switches between `nil` and a value. They lose their local state, their DOM
nodes and keyboard focus.

```clojure
;; not flagged today: order-summary mounts again each time discount? changes
(defn checkout-panel [discount?]
  [:div
   (when discount?
     [discount-note])
   [order-summary]])
```

A run with React and the elements Reagent creates for this form showed four mounts of `order-summary` in four renders
that toggle `discount?`, and one mount for each of the forms below.

An empty props map before the first child keeps the positions stable, and CP-0143 stops suggesting its removal. But the
map does not say why it is there, so a reader can remove it and bring the problem back.

### Fix

A rule in the `reagent` group, tier `bugs`, for a fragment (`:<>`) or a native element keyword whose first child may be
`nil` and that has at least one child after it:

- **Flag** when there is no props map before the first child, as in the example above.
- **Optionally flag at cleanup level** when an empty `{}` holds the positions, as a hint to write the intent in a way
  that does not depend on the props slot.

The hint names the forms that keep every child mounted:

```clojure
;; key the children after the conditional one
[:div
 (when discount? [discount-note])
 ^{:key "summary"} [order-summary]]

;; or move the conditional child last, when the visual order allows it
[:div
 [order-summary]
 (when discount? [discount-note])]
```

Moving a child changes the visual order, so the hint offers it as an option, never as the only fix. An empty `{}` before
the first child also works, so the bug-tier finding does not fire when one is there.

"May be `nil`" is conservative: `when`, `when-not`, `when-let`, `when-some`, `if` with no else branch, `and`, `cond`
with no `:else`, and a symbol or call whose value the rule cannot see. A vector, string, number or keyword literal is
never `nil`. Leave alone a first child that already has a key, a component call (`[my-panel …]`, where the map is an
argument), and anything quoted, discarded or inside a style declaration or data `def`, as `empty-fragment-props` does.

### Tests

One test per kind of first child, flagged or left alone; a test that the keyed and reordered forms are not flagged; a
test that `[my-panel (when x [a]) [b]]` is left alone.

<!-- SECTION:DESCRIPTION:END -->

## Definition of Done

<!-- DOD:BEGIN -->

- [ ] #1 After merge, delete the branch locally and on GitHub, and remove its worktree when the work used one

<!-- DOD:END -->
