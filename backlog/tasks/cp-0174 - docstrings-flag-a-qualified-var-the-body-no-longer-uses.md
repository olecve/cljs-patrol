---
id: CP-0174
title: "docstrings: flag a qualified var the body no longer uses"
status: Idea
assignee: []
created_date: "2026-12-22T19:00:00Z"
labels:
  - docstrings
priority: medium
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

A docstring names a function of another namespace that the body no longer calls. After a refactor the docstring goes
stale and sends the reader to the wrong function.

```clojure
;; flagged
(defn order-total
  "Sums the lines with `cart/line-sum`."
  [order]
  (reduce + (map :price (:lines order))))

;; fix
(defn order-total
  "Sums the prices of the order lines."
  [order]
  (reduce + (map :price (:lines order))))
```

### Proposed

Report a backticked `alias/var` in a docstring when the alias resolves through the `ns` form and the body has no
reference to that var. Plain prose is not read.

### Open questions

- A docstring that points to a related function on purpose, such as "See `cart/line-sum`.", is a false finding. Decide
  between a carve-out for a leading "See", or shipping the rule off by default.
- Whether a reference in a nested `fn` or a `letfn` of the body counts. Proposed: yes.

### Measure first

Run the rule on a few real code bases and count the findings that are not stale before choosing the default level.

<!-- SECTION:DESCRIPTION:END -->

## Definition of Done

<!-- DOD:BEGIN -->

- [ ] Tests cover a stale reference, a used reference, a reference through `:refer`, and a "See" reference.
- [ ] Rule docs updated.

<!-- DOD:END -->
