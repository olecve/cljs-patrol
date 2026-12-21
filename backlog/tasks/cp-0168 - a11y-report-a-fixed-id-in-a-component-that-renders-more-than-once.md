---
id: CP-0168
title: "a11y: report a fixed id in a component that renders more than once"
status: Idea
assignee: []
created_date: "2026-12-21T15:00:00Z"
labels:
  - a11y
priority: low
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

An `:id` that is a string literal is the same in every instance of its component. When the component renders twice on
one page, the id is there twice. `aria-labelledby`, a label's `for` and `getElementById` then reach the first one only:

```clojure
(defn sort-menu []
  [:div
   [:span {:id "sort-label"} "Sort by"]
   [:select {:aria-labelledby "sort-label"} ...]])

(defn table-header []
  [:div [sort-menu] [filters]])

(defn table-footer []
  [:div [sort-menu] [pager]])
```

Add a rule, `fixed-id-in-reused-component`, in the `a11y` group.

### Flagged

A literal string `:id` in a component that the run renders from more than one place, or inside a `for` or `map`.

### Fix

Make the id per instance with `use-id`, or build it from the instance's data, such as a row key.

### Left alone

- A component rendered from one place only.
- An id built from an argument.

### Open questions

- Two render sites can be on different pages, or behind conditions that never hold together. Without page-level
  knowledge the rule reports those too. A narrower first step: report a literal `:id` inside a `for` or `map` body only.
- Components passed as values, rendered through `:>`, or rendered from another project.

<!-- SECTION:DESCRIPTION:END -->

## Definition of Done

<!-- DOD:BEGIN -->

- [ ] #1 After merge, delete the branch locally and on GitHub, and remove its worktree when the work used one

<!-- DOD:END -->
