---
id: CP-0167
title: "reagent: report a DOM lookup from the whole document"
status: Idea
assignee: []
created_date: "2026-12-21T15:00:00Z"
labels:
  - reagent
priority: low
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

Code that finds an element by a selector or an id from the whole document goes around React. It depends on markup that
another component owns, it finds the wrong element when that component renders twice, and it finds nothing when the
markup changes, with no error:

```clojure
(defn focus-menu-trigger! []
  (some-> (.getElementById js/document "menu") (.querySelector "button") .focus))

(reg-fx ::focus-first-row
  (fn [_] (some-> (.querySelector js/document "#table-row-1") .focus)))
```

Add a rule, `document-lookup`, in the `reagent` group. Tier `cleanup`, `:warning` by default, off until a project turns
it on, since existing code usually needs a baseline.

### Flagged

A call of `.querySelector`, `.querySelectorAll`, `.getElementById`, `.getElementsByClassName` or `.getElementsByTagName`
on `js/document`, or on `(.-body js/document)`, outside test files.

### Fix

Keep a ref to the element in the component that renders it, with `:ref` or `use-ref`. When code outside the component
must reach it, store the element from a stable ref callback, or look it up from an element you already hold, with
`.closest` or `.querySelector` on that element.

### Left alone

- A lookup on an element, `(.querySelector container "...")` and `(.closest element "...")`.
- Test files, by `:tests :paths`.
- `js/document.activeElement` and `(.-body js/document)` on their own.

### Open questions

- Whether to allow a configured list of ids that the page shell owns, such as a portal root or an app root.

<!-- SECTION:DESCRIPTION:END -->

## Definition of Done

<!-- DOD:BEGIN -->

- [ ] #1 After merge, delete the branch locally and on GitHub, and remove its worktree when the work used one

<!-- DOD:END -->
