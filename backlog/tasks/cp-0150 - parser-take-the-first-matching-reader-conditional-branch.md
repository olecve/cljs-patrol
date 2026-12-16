---
id: CP-0150
title: "parser: take the first matching reader conditional branch"
status: Idea
assignee: []
created_date: "2026-12-16T09:00:00Z"
labels:
  - parser
dependencies: []
priority: low
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

The platform view of a `.cljc` file prefers the branch of the platform over `:default`, wherever each one stands. The
Clojure reader takes the first branch that matches, and `:default` always matches:

```clojure
#?(:default 1 :cljs 0.5) ;; the reader gives 1, the :cljs view gives 0.5
```

So a rule can report a value that the program never uses. The view is shared, so this applies to every group. The test
`cljs-view-prefers-cljs-over-default` pins the current result.

### Fix

In `platform-nodes` of `cljs-patrol.parser`, take the first branch, in source order, whose feature is the platform or
`:default`. Check the other readers of reader conditionals in the parser for the same choice.

### Tests

`:default` before and after the platform branch, for `#?` and `#?@`, in the `:clj` and `:cljs` views. Change the test
that pins the current result.

<!-- SECTION:DESCRIPTION:END -->

## Definition of Done

<!-- DOD:BEGIN -->

- [ ] #1 After merge, delete the branch locally and on GitHub, and remove its worktree when the work used one

<!-- DOD:END -->
