---
id: CP-0141
title: "reagent: flag an empty props map on a native element"
status: Idea
assignee: []
created_date: "2026-12-11T07:10:15Z"
labels:
  - reagent
dependencies:
  - CP-0143
priority: low
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

`empty-fragment-props` flags an empty `{}` only on a fragment. The same empty map on a native element passes:

```clojure
;; not flagged today
(defn summary-card [title]
  [:div {}
   [:h2 title]
   [details]])
```

Here the `{}` configures nothing and can go.

### Fix

Flag an empty `{}` on a native element keyword (`:div`, `:span`, `:section`, ...) under the same rule or a sibling rule
with the same severity, but only when dropping it cannot move the children: when the first child is a vector, string,
number or keyword literal.

```clojure
;; fix
(defn summary-card [title]
  [:div
   [:h2 title]
   [details]])
```

Leave it alone when the first child may be `nil`, such as a `when`, an `if` without an else, a symbol, a call or a
deref. Reagent reads a native element's second item as its props when it is a map or `nil`, and its children then start
after it. Without the `{}`, a `nil` first child is read as props and every later child moves one place forward, so
React, which matches children without keys by position, unmounts and mounts them again whenever the first child switches
between `nil` and a value:

```clojure
;; left alone: without the {}, order-table moves and remounts when shipped? changes
(defn order-view [shipped?]
  [:div {}
   (when shipped?
     [tracking-banner])
   [order-table]])
```

Keep the current skips: a `{}` holding anything, a `{}` under metadata, quoted or discarded forms, style declarations,
the ns form and data `def`s (a Malli entry such as `[:map {} ...]` is data). Leave component calls alone: in
`[component {}]` the map is an argument the component receives.

CP-0143 makes the same change to the fragment case.

<!-- SECTION:DESCRIPTION:END -->

## Definition of Done

<!-- DOD:BEGIN -->

- [ ] #1 After merge, delete the branch locally and on GitHub, and remove its worktree when the work used one

<!-- DOD:END -->
