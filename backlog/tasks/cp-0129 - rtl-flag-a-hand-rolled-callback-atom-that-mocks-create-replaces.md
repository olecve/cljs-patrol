---
id: CP-0129
title: "react-testing-library-cljs: flag a hand-rolled callback atom that mocks/create replaces"
status: Idea
priority: low
labels: ["react-testing-library-cljs", "cljs"]
created_date: "2026-12-08"
updated_date: ""
references: []
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

A test that records a callback's calls in its own atom repeats what `react-testing-library-cljs.mocks/create` does:

```clojure
;; flagged
(let [calls (atom [])]
  (render! [checkbox {:on-change #(swap! calls conj %)}])
  (click! (get-by-role "checkbox"))
  (is (= [true] @calls)))

;; fix
(let [on-change (mocks/create)]
  (render! [checkbox {:on-change on-change}])
  (click! (get-by-role "checkbox"))
  (is (= [[true]] (mocks/calls on-change))))
```

### Fix

In the `react-testing-library-cljs` group, report an atom bound in a `let` when an `:on-*` prop value only `swap!`s or
`reset!`s it and every other use is a deref inside an assertion. Leave alone an atom that is component state, is passed
to the component, or is changed elsewhere in the test. Check the `mocks` API at the pinned library version before
writing the hint.

<!-- SECTION:DESCRIPTION:END -->
