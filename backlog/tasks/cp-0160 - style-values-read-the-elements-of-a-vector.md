---
id: CP-0160
title: "style-values: read the elements of a vector"
status: Done
assignee: []
created_date: "2026-12-17T12:00:00Z"
labels:
  - style-values
dependencies: []
priority: medium
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

Garden joins `[[a b]]` with spaces and `[a b]` with commas. The rule does not read a vector, so a raw value in it
passes. A flat vector for a property that takes spaces gives CSS that the browser drops, and nothing reports it.

### Flagged

```clojure
(defclass lid-shape []
  {:border-radius [["5px" 0]]})

(defclass rim-shape []
  {:border-radius [app.tokens/radius-4 0]})
```

### Left alone

```clojure
(defclass cup-shape []
  {:border-radius [[app.tokens/radius-4 0]]})
```

<!-- SECTION:DESCRIPTION:END -->

## Definition of Done

<!-- DOD:BEGIN -->

- [ ] #1 After merge, delete the branch locally and on GitHub, and remove its worktree when the work used one

<!-- DOD:END -->
