---
id: CP-0166
title: "reagent: report an inline ref callback with side effects"
status: Next
assignee: []
created_date: "2026-12-21T15:00:00Z"
labels:
  - reagent
priority: medium
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

A ref callback written inline is a new function on every render. React then calls the old one with `nil` and the new one
with the element, after each render. A callback that only stores the element does not care. A callback that does more
runs that work again on every render:

```clojure
;; focuses the input on every render, and takes the focus from wherever the user is
[:input {:ref #(some-> % .focus)}]

;; disconnects and starts a new observer on every render
[:div {:ref (fn [element]
              (some-> @observer .disconnect)
              (reset! observer (some-> element observe-size)))}]
```

Add a rule, `inline-ref-side-effect`, in the `reagent` group. Tier `bugs`, `:warning` by default.

### Flagged

A `:ref` prop whose value is an inline `fn` or `#(...)` that does more than store its argument: any call other than
`reset!` of an atom or `set!` of `.-current` with the argument, alone or under `when` or `some->` on the argument.

### Fix

Make the callback stable: create it once in `r/with-let` or a form-2 outer `let`, or with `use-callback`, and pass that.
When two callbacks share one element, combine them in one stable function and pick it by condition:

```clojure
(r/with-let [watch-and-remember! (fn [element]
                                   (watch! element)
                                   (remember! element))]
  [:span {:ref (cond
                 (and active? remembered?) watch-and-remember!
                 active? watch!
                 remembered? remember!)}])
```

### Left alone

- `#(reset! node %)`, `(fn [element] (reset! node element))` and `#(set! (.-current ref) %)`.
- A symbol or keyword as the ref, and a ref object from `use-ref` or `react/createRef`.

### Open questions

- A `do`, `when` or `let` around only a store and a `nil` check: count it as a store.
- Whether to follow a local binding of an inline `fn` in the same render body,
  `(let [ref-fn (fn ...)] [:div {:ref ref-fn}])`.

<!-- SECTION:DESCRIPTION:END -->

## Definition of Done

<!-- DOD:BEGIN -->

- [ ] #1 After merge, delete the branch locally and on GitHub, and remove its worktree when the work used one

<!-- DOD:END -->
