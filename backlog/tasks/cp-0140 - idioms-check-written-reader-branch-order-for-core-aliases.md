---
id: CP-0140
title: "idioms: check written reader branch order for core aliases"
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
  (:require #?(:default [sample.foreign :as c]
               :clj [clojure.core :as c]
               :cljs [clojure.core :as c])))
(vec (distinct (c/map inc rows)))
```

Wrong hint:

```text
Thread it: (->> rows (c/map inc) distinct vec)
```

The first matching :default branch selects sample.foreign on both platforms. Projected alias maps incorrectly establish
core data slots for c/map.

Verified on main at `eef72f4812727e4a3dd75236880e85835e9da0b0` with a plain three-call chain.

### Fix

Respect written reader branch order when establishing aliases, or decline core certainty when written targets disagree.
Keep branch identities compatible with CP-0091.

Related:
[CP-0091](cp-0091%20-%20Clojure-support-keep-baseline-identities-and-show-a-finding-of-both-cljc-branches-once.md).

<!-- SECTION:DESCRIPTION:END -->
