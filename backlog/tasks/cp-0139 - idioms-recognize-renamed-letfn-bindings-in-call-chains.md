---
id: CP-0139
title: "idioms: recognize renamed letfn bindings in call chains"
status: Idea
priority: medium
labels: ["idioms", "clj", "cljs"]
created_date: "2026-12-10"
updated_date: ""
references: []
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

At the default weight and threshold, `nested-call-chain` gives a wrong hint for this input:

```clojure
(ns sample
  (:require [clojure.core :refer [letfn] :rename {letfn bind}]))
(bind [(map [_ xs] xs)]
  (vec (distinct (map inc rows))))
```

Wrong hint:

```text
Thread it: (->> rows (map inc) distinct vec)
```

The chain calls the local map function. Its data slot is unknown, so the rule cannot establish a safe thread.

Verified on main at `eef72f4812727e4a3dd75236880e85835e9da0b0` with a plain three-call chain.

### Fix

Resolve renamed binding heads before using core data slots, or conservatively skip uncertain bindings. Follow the scope
migration in CP-0122.

Related: [CP-0122](cp-0122%20-%20clojure-support-switch-the-groups-own-local-binding-checks-to-the-scope-model.md).

<!-- SECTION:DESCRIPTION:END -->
