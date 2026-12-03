---
id: CP-0104
title: "reagent: flag an effect hook without a dependency vector"
status: Idea
priority: medium
labels: ["reagent", "cljs"]
created_date: "2026-12-03"
updated_date: "2026-12-03"
references: []
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

An effect hook called with one argument runs after every render. That is legal React, but in most code it is an
accident.

```clojure
;; flagged
(use-effect
 (fn []
   (sync-width!)
   nil))

;; fix
(use-effect
 (fn []
   (sync-width!)
   nil)
 [width])
```

Left alone:

```clojure
;; an empty vector: run once
(use-effect
 (fn []
   (subscribe!)
   unsubscribe!)
 [])
```

### Why

An effect that runs on every render can loop, refetch or measure the layout far more often than intended.

### Fix

Report a one-argument call to `reagent.hooks/use-effect`, `use-layout-effect` or `use-insertion-effect`, resolved
through the namespace's imports. Make the rule configurable, since one-argument effects are allowed: a cleanup-tier rule
that a project can leave out of `--fail-on`, or a config flag.

<!-- SECTION:DESCRIPTION:END -->
