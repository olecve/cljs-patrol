---
id: CP-0101
title: "reagent: flag a defclass call in the props slot of a Hiccup vector"
status: In Progress
priority: high
labels: ["reagent", "spade", "cljs"]
created_date: "2026-12-03"
updated_date: "2026-12-03"
references: []
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

A `defclass` returns a class name string. Written where a Hiccup vector takes its props map, the string is not props:
Reagent renders it as a text child, and the class name shows on the page.

```clojure
;; flagged
(defclass row-style []
  {:display :flex})

(defn row [items]
  [:div (row-style)
   items])

;; flagged: in a nested element too
(defn card [title]
  [:section
   [:h2 (title-style)
    title]])

;; fix: a defattrs, which returns the props map
(defattrs row-attrs []
  {:display :flex})

(defn row [items]
  [:div (row-attrs)
   items])

;; fix: the class under :class
(defn row [items]
  [:div {:class (row-style)}
   items])
```

Left alone:

```clojure
;; a defattrs call in the props slot
(defn row [items]
  [:div (row-attrs)
   items])
```

### Why

The page shows a class name as text, and the element gets no style. No error is raised.

### Fix

Report a call to a known `defclass` in position 1 of a keyword-headed Hiccup vector. The `defclass` vars are already
known to `defclass-as-sole-attr`. The hint offers both fixes: a `defattrs`, or `{:class (row-style)}`.

### Notes

A `defclass` call as a later child renders the class name as text too. Decide whether to report it in the same rule, as
a second shape. The two rules together mean: `defattrs` for the whole props, `{:class …}` for a `defclass`.

### Decisions

Settle these before starting:

- **Later child:** a `defclass` call as a later child also renders as text, but some code may pass a class string on
  purpose. Proposed: a second rule, not part of this one.
- **Tier:** bugs, since the page shows text.
- **Wrapped calls:** a call inside `(when …)` or `(if …)` in the props slot counts too.

Plan: reuse the `defclass` data that `defclass-as-sole-attr` collects; record each call in the props slot as a usage;
report in `analyze*` when it resolves to a known `defclass`. Cross-root evidence comes from CP-0100.

<!-- SECTION:DESCRIPTION:END -->
