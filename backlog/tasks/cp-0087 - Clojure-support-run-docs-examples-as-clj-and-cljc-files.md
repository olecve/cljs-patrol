---
id: CP-0087
title: "Clojure support: run docs examples as .clj and .cljc files"
status: Done
labels: ["core", "docs", "clj"]
milestone: m-1
created_date: "2026-11-28"
updated_date: "2026-11-28"
references:
  - https://github.com/olecve/cljs-patrol/pull/198
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

The docs examples runner writes every example to `core.cljs` or `core_test.cljs`. A `clojure` fence does not test
Clojure support, so a `.clj` example in a rule page checks nothing about `.clj`.

### Why

ADR 0004 makes the rule docs examples tests. Clojure support needs the same proof for `.clj` and `.cljc` files.

### Fix

Let a fence name its file type, and write the example to a file with that extension:

````markdown
```clojure clj
(when (not ready?) (start!))
```
````

Keep `.cljs` as the default, so the existing examples do not change.

### Order

Before CP-0078 adds `.clj` examples to the rule pages.

<!-- SECTION:DESCRIPTION:END -->
