---
id: CP-0107
title: "malli: flag a size enum outside a configured scale"
status: Idea
priority: low
labels: ["reagent", "cljs"]
created_date: "2026-12-03"
updated_date: "2026-12-03"
references: []
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

A component library settles on one size scale, and new components keep inventing another spelling.

```clojure
;; flagged, with the configured scale :small :medium :large
[:size {:optional true}
 [:enum :sm :md :lg]]

;; fix
[:size {:optional true}
 [:enum :small :medium :large]]
```

Left alone:

```clojure
;; another key
[:variant [:enum :sm :md]]
```

### Why

Two spellings of the same scale make every caller look up which one a component takes.

### Fix

Report a Malli `[:enum …]` directly under a configured key (default `:size`) with values outside the configured set. The
key and the values come from config. Off by default.

<!-- SECTION:DESCRIPTION:END -->
