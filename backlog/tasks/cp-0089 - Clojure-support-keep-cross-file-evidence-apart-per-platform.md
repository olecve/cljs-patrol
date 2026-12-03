---
id: CP-0089
title: "Clojure support: keep cross-file evidence apart per platform"
status: Idea
labels: ["core", "tests", "idioms", "clj", "cljs"]
milestone: m-1
created_date: "2026-11-28"
updated_date: "2026-11-28"
references: []
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

Rules that collect evidence across files mix the platforms. A `.clj` definition can hide a `.cljs` finding:

```clojure
;; src/shared.cljs
(def label "client")
;; src/shared.clj
(def label "server")
;; test: (is (= "client" shared/label)) is no longer flagged by literal-constant-assertion
```

`literal-constant-assertion` keeps one value per var, and the idioms rules call a var a function only when every
definition of it, from `.clj` and `.cljs` together, is one.

### Why

With `.clj` files read, a backend definition must not change a frontend finding, or the other way round.

### Fix

Key the collected definitions and usages by platform as well as by var, and decide each finding with the evidence of its
own platform.

### Order

After CP-0088.

<!-- SECTION:DESCRIPTION:END -->
