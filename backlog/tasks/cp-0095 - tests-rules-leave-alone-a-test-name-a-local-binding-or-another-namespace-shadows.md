---
id: CP-0095
title: "tests rules: leave alone a test name that a local binding or another namespace shadows"
status: Idea
labels: ["tests", "clj", "cljs"]
milestone: m-1
created_date: "2026-11-28"
updated_date: "2026-11-28"
references:
  - https://github.com/olecve/cljs-patrol/pull/197
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

After CP-0090, `deftest-leading-article`, `assertion-message-inline` and `conditional-assertion` leave a bare `is`,
`deftest` or `testing` alone only when the file defines that name at the top level. Two other shadows still get
findings:

```clojure
(let [is validate]
  (is (pos? n) "n must be positive"))   ;; a local binding named is

(ns my.app.check (:require [my.validation :refer [is]]))
(is (pos? n) "n must be positive")      ;; is referred from a namespace that is not clojure.test
```

### Why

These are false findings on code that is not a test assertion. A first try in PR 197 handled them and lost real findings
instead, so the check failed closed.

### Fix

Leave a bare test name alone when, and only when:

- a local binding in scope at the form binds it: the binding of that arity only, and only after the binding exists (not
  in its own initializer);
- the namespace imports it from a namespace that is not `clojure.test` or `cljs.test`, after `:rename` and per platform
  branch, read by the exact reader of CP-0094.

Read the bindings of a test body once per file and cache them, so the check stays linear in the number of forms.

### Notes

Acceptance tests, each with main's result:

1. `(defn helper ([] (is true "m")) ([is] is))` with `clojure.test/is` referred keeps the finding in the first arity.
2. `(:require [my.validation :refer [is] :rename {is validate}] [clojure.test :refer :all])` then `(is true "m")` keeps
   the finding: `is` is `clojure.test/is`.
3. A `deftest` with 2,000 `(is (= 1 1))` analyzes as fast as on main (about 45 ms then, against 5.7 s in the first try).
4. The two examples under Problem get no finding.

### Order

After CP-0090 and CP-0094.

<!-- SECTION:DESCRIPTION:END -->
