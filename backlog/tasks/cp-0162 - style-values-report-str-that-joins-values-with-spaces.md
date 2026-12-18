---
id: CP-0162
title: "style-values: report a str call that joins values with spaces"
status: In Progress
assignee: []
created_date: "2026-12-18T12:00:00Z"
labels:
  - style-values
dependencies:
  - CP-0161
priority: medium
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

A `str` call that joins several values hides its spaces in strings. A missing space gives a value that the browser drops
without a message:

```clojure
(defclass crate-frame []
  {:border (str "2px solid" tokens/ink)})
```

A Garden vector, `[[…]]`, puts the spaces in. Add a rule, `str-joined-value`, that needs no config.

### Flagged

```clojure
(defclass crate-frame []
  {:border (str "1px solid " tokens/ink)})
```

### Fix

```clojure
(defclass crate-frame []
  {:border [["1px" :solid tokens/ink]]})
```

### Left alone

```clojure
(defclass crate-edge [size]
  {:padding (str size "px")})

(defn crate [size]
  [:div {:style {:margin (str size " 0")}}])
```

<!-- SECTION:DESCRIPTION:END -->

## Definition of Done

<!-- DOD:BEGIN -->

- [ ] #1 After merge, delete the branch locally and on GitHub, and remove its worktree when the work used one

<!-- DOD:END -->
