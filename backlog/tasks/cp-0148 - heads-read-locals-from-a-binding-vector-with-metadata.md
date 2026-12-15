---
id: CP-0148
title: "heads: read locals from a binding vector with metadata"
status: Idea
assignee: []
created_date: "2026-12-15T12:00:00Z"
labels:
  - heads
dependencies: []
priority: low
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

The shared scope lookup in `cljs-patrol.heads` misses a local when metadata sits on the binding vector of a
destructuring form. The local then does not shadow a core head, and rules that check `locally-bound?` or resolve heads
treat the call as the core macro:

```clojure
(let [{:keys ^:private [when]} {:when (fn [_ x] (record! x))}]
  (when true js/undefined)) ;; read as core when, but calls the local
```

A review of `effect-returns-undefined` found this case. Every rule that relies on the lookup sees the same miss.

### Fix

Unwrap metadata on binding vectors and destructuring keys (`:keys`, `:syms`, `:strs`, `:as`, nested maps and vectors)
before the lookup collects names. Keep the lookup conservative: when a binding form cannot be read, treat the names as
possibly bound.

### Tests

A `:keys` vector with metadata, a nested destructuring map with metadata, and a plain vector binding with metadata, each
shadowing a core head.

<!-- SECTION:DESCRIPTION:END -->

## Definition of Done

<!-- DOD:BEGIN -->

- [ ] #1 After merge, delete the branch locally and on GitHub, and remove its worktree when the work used one

<!-- DOD:END -->
