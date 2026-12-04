---
id: CP-0114
title: "typography: join evidence across roots"
status: Idea
priority: medium
labels: ["typography", "cljs"]
created_date: "2026-12-04"
updated_date: "2026-12-04"
references:
  - https://github.com/olecve/cljs-patrol/pull/203
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

Since CP-0100, the `re-frame`, `spade`, `reagent` and `idioms` groups decide from the evidence of every root in a run,
so `cljs-patrol src test` and `cljs-patrol .` give the same findings. `typography` still decides from one root's
evidence: it groups token references by the style that holds them.

```clojure
;; src/app/styles.cljs
(defclass label-style []
  {:font tokens/label-small-font})

;; test/app/styles.cljs: a test fixture that defines a style of the same name
(defclass label-style []
  {:font tokens/caption-medium-font})
```

Joined naively across roots, the two `label-style` definitions would look like one style mixing two token groups, a
false `mixed-token-groups` finding.

### Why

A run's findings must not depend on how its folders are passed. That is the rule CP-0100 set for the other groups.

### Fix

Give each style definition an identity that tells separate definitions apart (file and position, or namespace and file),
then group token references by that identity across the whole run, and report each finding once, in its own root.

### Notes

The acceptance check from CP-0100 applies: for each test project and real project, the findings of `src test` passed as
two roots equal the findings of their parent passed as one root.

<!-- SECTION:DESCRIPTION:END -->
