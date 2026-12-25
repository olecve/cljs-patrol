---
id: CP-0129
title: "react-testing-library-cljs: flag a hand-rolled callback atom that mocks/create replaces"
status: Done
priority: low
labels: ["react-testing-library-cljs", "cljs"]
created_date: "2026-12-08"
updated_date: "2026-12-25"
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
(let [[on-change calls] (mocks/create)]
  (render! [checkbox {:on-change on-change}])
  (click! (get-by-role "checkbox"))
  (is (= [true] @calls)))
```

### Fix

Added the opt-in cleanup rule `callback-mock-atom`. In a test-file `let`, it reports the atom initializer when a single
`on-` prop callback appends its argument with `conj`, resets the atom to its argument, increments it, or resets it to
`true`. The callback can be inline or bound earlier in the same `let`, in a vector's props map or in `assoc`, including
a `->` step. Other uses must be derefs inside `is`, including configured assertion wrappers. The atom must start where
`mocks/create` does for the shape: `[]` for `conj`, `0` for an increment, `nil` for a reset to the argument, `false` or
`nil` for a reset to `true`. A re-frame vector is not read as props, and a use inside a syntax-quote blocks the finding.

The rule leaves alone component state, atoms passed to functions, other mutations, shared callbacks, extra arguments or
work, reads outside assertions, and shadowed names. Atoms outside `let`, production files, comments and quoted forms are
outside its scope.

<!-- SECTION:DESCRIPTION:END -->
