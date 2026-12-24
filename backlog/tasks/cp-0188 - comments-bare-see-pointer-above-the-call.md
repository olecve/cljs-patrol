---
id: CP-0188
title: "comments: report a bare See pointer above a call to the same var"
status: Idea
assignee: []
created_date: "2026-12-24T16:00:00Z"
labels:
  - comments
priority: low
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

A comment that only points to a var, directly above a call to that var, tells the reader nothing the call does not.

```clojure
;; reported
(defn can-edit? [user doc]
  ;; See `permissions/editor?`.
  (permissions/editor? user doc))

;; left alone: the pointer leads somewhere the code does not
;; See `permissions/editor?` for who counts as an editor.
(def edit-roles #{:owner :editor})
```

No common linter compares a line comment with the code next to it. Broader checks, such as comment words that all appear
in the next lines, a trailing "see" pointer, or frames like "How long", flag useful comments too often. This narrow
shape is the safe one, but there is little evidence yet of how often it occurs.

### Proposed

An experimental rule (see CP-0185) in the `comments` group: report an own-line comment block whose whole text is
`See <symbol>`, with optional backticks and a final period, when that symbol is the head of a call within the next eight
lines of the same enclosing form.

### Open questions

- Is there enough evidence to build it? Proposed: build it experimental, and collect findings from projects that turn it
  on before it graduates.

<!-- SECTION:DESCRIPTION:END -->

## Definition of Done

<!-- DOD:BEGIN -->

- [ ] The reported example gives one finding when the rule is on.
- [ ] A pointer with more words, or to a var not called below it, is left alone.
- [ ] Rule docs explain why broader comment checks were not taken.

<!-- DOD:END -->
