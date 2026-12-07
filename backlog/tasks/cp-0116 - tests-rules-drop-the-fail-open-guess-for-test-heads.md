---
id: CP-0116
title: "tests rules: drop the fail-open guess for test heads"
status: Idea
priority: medium
labels: ["tests", "clj", "cljs"]
milestone: m-1
created_date: "2026-12-04"
updated_date: "2026-12-04"
references:
  - https://github.com/olecve/cljs-patrol/pull/197
  - https://github.com/olecve/cljs-patrol/pull/204
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

Since CP-0090, the `tests` rules check a bare `is`, `deftest` or `testing` unless the file clearly makes the name
something else, and a qualified head they cannot resolve also counts as a test head. That guess was needed because the
shared reader read imports only in part. CP-0094 now reads them exactly, so the rules can resolve test heads the way the
compiler does and stop guessing.

```clojure
;; resolved exactly now: t/is is clojure.test/is through the alias
(ns app.core-test
  (:require
   [clojure.test :as t]))

(t/deftest sum-adds
  (t/is (= 3 (+ 1 2)) "Sum"))
```

### Why

A guess reports on heads that are not test macros and misses ones it cannot read. Exact resolution removes both.

### Fix

Resolve test heads through the namespace's imports, per platform, and remove the fail-open branch. Keep the
`:tests :lint-as` mapping for wrapper macros.

### Notes

Depends on CP-0122 (the `tests` group switched to the scope model of CP-0113): a test name that a local binding shadows
must resolve to the local first, or dropping the guess loses findings. CP-0095 covers names shadowed by locals and other
namespaces; do these two together or in that order. Compare every finding of the `tests` group with main on the test
projects and on real Clojure projects before and after.

<!-- SECTION:DESCRIPTION:END -->
