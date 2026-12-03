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

### Decisions

Settle these before starting:

- **Tier:** cleanup with no config, left out of `--fail-on` by projects that allow one-argument effects. Proposed: yes.
- **React interop:** also report `react/useEffect` and the other React effect hooks called directly.

Plan: a per-call check in the `reagent` group, with heads resolved through imports.

<!-- SECTION:DESCRIPTION:END -->
