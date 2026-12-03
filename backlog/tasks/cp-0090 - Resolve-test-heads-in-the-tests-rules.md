---
id: CP-0090
title: "Resolve test heads in the tests rules"
status: Done
labels: ["tests", "clj", "cljs"]
priority: medium
milestone: m-1
created_date: "2026-11-28"
updated_date: "2026-11-28"
references:
  - https://github.com/olecve/cljs-patrol/pull/197
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

`deftest-leading-article`, `assertion-message-inline` and `conditional-assertion` match `deftest`, `is` and `testing` by
name. A namespace that defines its own `is`, such as a validation helper in non-test code, gets
`assertion-message-inline` findings:

```clojure
(ns my.app.check)
(defn is [x message] (when-not x (throw (ex-info message {}))))
(is (pos? n) "n must be positive") ;; flagged, but this is not clojure.test
```

### Why

A false finding on ordinary code makes users turn the rule off. The risk grows with `.clj` files, where such helpers are
more common.

### Fix

Resolve the head through the namespace's requires and refers, as the other tests rules do with the `test-file?` gate,
and check only `clojure.test` and `cljs.test` forms.

<!-- SECTION:DESCRIPTION:END -->
