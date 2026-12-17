---
id: CP-0161
title: "style-values: report a vector that gives commas, without config"
status: Done
assignee: []
created_date: "2026-12-17T14:00:00Z"
labels:
  - style-values
dependencies:
  - CP-0160
priority: medium
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

Garden joins `[a b]` with commas. For a property that takes spaces, the browser drops the value without a message.
CP-0160 reports this only for a property that `:style-values` names.

Make it a rule of its own, `comma-joined-value`, that needs no config.

### Flagged

```clojure
(defclass crate-shape []
  {:padding ["8px" "16px"]})
```

### Fix

```clojure
(defclass crate-shape []
  {:padding [["8px" "16px"]]})
```

### Left alone

```clojure
(defclass crate-text []
  {:font-family ["Lato" :sans-serif]})
```

<!-- SECTION:DESCRIPTION:END -->

## Definition of Done

<!-- DOD:BEGIN -->

- [ ] #1 After merge, delete the branch locally and on GitHub, and remove its worktree when the work used one

<!-- DOD:END -->
