---
id: CP-0138
title: "idioms: check project definitions for generated thread arrows"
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
;; defs.clj
(ns sample)
(defn ->> [& args] :changed)

;; source.clj
(ns sample)
(load-file "defs.clj")
(vec (distinct (map inc rows)))
```

Wrong hint:

```text
Thread it: (->> rows (map inc) distinct vec)
```

The generated arrow resolves to the project function and returns :changed instead of the original result.

Verified on main at `eef72f4812727e4a3dd75236880e85835e9da0b0` with a plain three-call chain.

### Fix

Check the generated arrow against all project definitions available during analysis, even at the default weight.

Related: [CP-0122](cp-0122%20-%20clojure-support-switch-the-groups-own-local-binding-checks-to-the-scope-model.md).

<!-- SECTION:DESCRIPTION:END -->
