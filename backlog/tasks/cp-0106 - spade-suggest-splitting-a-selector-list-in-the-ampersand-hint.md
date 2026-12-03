---
id: CP-0106
title: "spade: suggest splitting a selector list in the spade-ampersand-not-at-start hint"
status: Idea
priority: low
labels: ["spade", "cljs"]
created_date: "2026-12-03"
updated_date: "2026-12-03"
references: []
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

Garden replaces only the leading `&` of a string selector. In a selector list, the later `&` stays as text:

```clojure
;; flagged today by spade-ampersand-not-at-start
(defclass item-style []
  ["&:hover, &:focus-visible"
   {:outline "2px solid"}])

;; compiles to .item-style:hover,&:focus-visible

;; fix
(defclass item-style []
  ["&:hover" "&:focus-visible"
   {:outline "2px solid"}])
```

The rule reports this already, but its hint moves the `&` to the front, which does not fit a list.

### Fix

When the selector is a comma-separated list, the hint suggests one string per selector in the same vector.

### Notes

Checked against Garden: whitespace in a selector that starts with `&` is fine. `"& > li"` compiles to `.item-style>li`,
and `"&:has(.button [aria-expanded=true])"` keeps its descendant combinator. Only the list case leaves a literal `&`.

<!-- SECTION:DESCRIPTION:END -->
