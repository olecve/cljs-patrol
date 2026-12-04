---
id: CP-0115
title: "reagent and react-testing-library-cljs: skip re-frame event vectors"
status: Idea
priority: medium
labels: ["reagent", "react-testing-library-cljs", "cljs"]
created_date: "2026-12-04"
updated_date: "2026-12-04"
references:
  - https://github.com/olecve/cljs-patrol/pull/202
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

`hiccup/re-frame-vector?` tells a re-frame event or effect vector from Hiccup, including a vector bound in a `let` and
passed to a re-frame call (CP-0099). `a11y`, `forbid-props` and `inline-handler-logic` skip such vectors. The other
`reagent` rules and `react-testing-library-cljs` do not, so event data whose head is a plain keyword can still be read
as a view.

```clojure
;; event data, not a rendered fragment
(rf/dispatch [:<> {:source :menu}])

(let [event [:div {:id "x"}]]
  (rf/dispatch event))
```

### Why

A finding on data the code never renders is a false finding, and its fix would change an event payload.

### Fix

Check each Hiccup rule of `reagent` (`defclass-as-sole-attr`, `redundant-into-hiccup`, `empty-fragment-props`,
`redundant-fragment`, `inline-component`, `discarded-hiccup`, `remounting-branch`, `controlled-input-dispatch`) and of
`react-testing-library-cljs` for vectors that `re-frame-vector?` recognizes, and skip them the way `a11y` does: call it
only for vectors that already produced a result, so real code pays nothing.

### Notes

Time it on a large project before and after, as CP-0099 did: an early version that called the check for every vector
slowed `a11y` by 40%.

<!-- SECTION:DESCRIPTION:END -->
