---
id: CP-0173
title: "reagent: flag a defattrs call as a :class value"
status: In Progress
assignee: []
created_date: "2026-12-22T17:00:00Z"
labels:
  - reagent
priority: medium
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

A `defattrs` returns a props map, `{:class "…"}`. Written as the value of `:class`, the map is not a class name, and the
element does not get the style. No error is raised.

```clojure
(defattrs row-attrs []
  {:display :flex})

;; flagged
(defn row [items]
  [:div {:class (row-attrs)}
   items])

;; fix: the props map in the props slot
(defn row [items]
  [:div (row-attrs)
   items])

;; fix: a defclass, when the element has other props
(defclass row-style []
  {:display :flex})

(defn row [items on-click]
  [:div {:class (row-style)
         :on-click on-click}
   items])
```

This is the mirror of CP-0101, a `defclass` call in the props slot. Together the two rules say: a `defattrs` call is the
whole props map, and a `defclass` call is a `:class` value.

### Fix

Report a call to a known `defattrs` that is the value of `:class` in a map literal. Report it at the call, so that each
misuse has its own baseline identity. Tier: bugs.

<!-- SECTION:DESCRIPTION:END -->

## Definition of Done

<!-- DOD:BEGIN -->

- [ ] Tests cover a reported call, a `defclass` call under `:class`, and a local that shadows the name.
- [ ] Rule docs updated.

<!-- DOD:END -->
