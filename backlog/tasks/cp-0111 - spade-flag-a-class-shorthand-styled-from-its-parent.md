---
id: CP-0111
title: "spade: flag a class shorthand styled from its parent's style"
status: Idea
priority: low
labels: ["spade", "reagent", "cljs"]
created_date: "2026-12-04"
updated_date: "2026-12-04"
references: []
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

A Hiccup tag with class shorthand, such as `[:span.summary …]`, gets its look from a nested `[:.summary …]` selector in
its parent's `defclass`. The element's style is hidden in another style.

```clojure
;; flagged
(defclass header-style []
  {:display :flex}
  [:.summary
   {:color :gray}])

(defn header [text]
  [:div {:class (header-style)}
   [:span.summary
    text]])

;; fix
(defclass summary-style []
  {:color :gray})

(defn header [text]
  [:div
   [:span {:class (summary-style)}
    text]])
```

### Why

A reader of the element cannot find its style by its name, and a change to the parent's style can restyle a child
without anyone noticing. A style of its own keeps the look next to the element and lets the unused-style checks see it.

### Fix

Report a nested class selector `[:.name …]` in a `defclass` or `defattrs` when the same namespace renders an element
with class shorthand `.name`. The hint asks for a style of its own on the element.

### Decisions

Settle these before starting:

- **State selectors:** a nested selector under a parent state, such as `"&[data-open='true']"` with `[:.summary …]`
  inside, can be legitimate, because the parent's state decides the child's look. Leave those alone, or suggest a data
  attribute on the child. Proposed: leave them alone in the first version.
- **Scope:** same namespace only, as a first version. A class shorthand used in another namespace is left alone.
- **Group:** `spade`, since the finding sits in the style.

<!-- SECTION:DESCRIPTION:END -->
