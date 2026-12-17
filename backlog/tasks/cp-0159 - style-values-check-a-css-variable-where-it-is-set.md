---
id: CP-0159
title: "style-values: check a CSS variable where it is set"
status: In Progress
assignee: []
created_date: "2026-12-17T10:00:00Z"
labels:
  - style-values
dependencies: []
priority: medium
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

A property that reads `var(--name)` needs an entry for that variable on the allow list. The list grows with each
variable, and the entry hides raw values that the variable gets.

### Flagged

```clojure
(defclass tag-large []
  {"--tag-radius" "5px"})

(defclass tag-base []
  {:border-radius "var(--tag-radius)"})
```

### Left alone

```clojure
(defclass tag-small []
  {"--tag-radius" app.tokens/radius-4})

(defclass tag-base []
  {:border-radius "var(--tag-radius)"})
```

### Decision

ADR 0021.

<!-- SECTION:DESCRIPTION:END -->

## Definition of Done

<!-- DOD:BEGIN -->

- [ ] #1 After merge, delete the branch locally and on GitHub, and remove its worktree when the work used one

<!-- DOD:END -->
