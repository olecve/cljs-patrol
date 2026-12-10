---
id: CP-0137
title: "idioms: leave nested call chains in case constants alone"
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
(ns sample)
(defn choose [x]
  (case x [(vec (sort (distinct rows)))] :hit :miss))
```

Wrong hint:

```text
Thread it: (-> rows distinct sort vec)
```

The vector is a case constant. Rewriting its contents changes the value matched by case.

Verified on main at `eef72f4812727e4a3dd75236880e85835e9da0b0` with a plain three-call chain.

### Fix

Skip chains in case constants with a conservative ancestor check before emitting a hint.

<!-- SECTION:DESCRIPTION:END -->
