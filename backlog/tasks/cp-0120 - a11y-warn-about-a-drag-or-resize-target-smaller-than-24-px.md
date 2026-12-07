---
id: CP-0120
title: "a11y: warn about a drag or resize target smaller than 24 px"
status: Idea
priority: low
labels: ["a11y", "spade", "cljs"]
created_date: "2026-12-07"
updated_date: ""
references:
  - https://www.w3.org/WAI/WCAG22/Understanding/target-size-minimum.html
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

A drag or resize handle is often styled as a thin strip:

```clojure
;; reported
(defclass panel-splitter []
  {:position :absolute
   :top 0
   :right 0
   :width "6px"
   :height "100%"
   :cursor :col-resize})
```

WCAG 2.2 success criterion 2.5.8 (Target Size, Minimum, level AA) asks for a pointer target of at least 24 by 24 CSS
pixels. A 6 px handle is hard to hit with a mouse and very hard with touch.

### Why

The cursor marks the element as a pointer target, and the literal size says it is small. Both are in one style form, so
the check needs no rendering.

### Fix

A cleanup-tier warning, not a gate. Report a spade style (`defclass`, `defattrs`) that sets a drag or resize cursor
(`col-resize`, `row-resize`, `ew-resize`, `ns-resize`, `nesw-resize`, `nwse-resize`, `grab`, `grabbing`, `move`) and a
literal `:width` or `:height` under 24 px. Hint: make the hit area at least 24 px, for example with transparent padding
or a `::before` that extends the handle, and keep the visible line thin.

### Left alone

- A size that is not a px literal (`"100%"`, a var, `calc(…)`).
- A style whose padding or a pseudo-element already extends the target to 24 px.

### Notes

The criterion has exceptions the check cannot see: the spacing exception (a 24 px circle around the target that does not
overlap another target), an equivalent control elsewhere (a keyboard-operable splitter), and essential presentation.
That is why it reports at the cleanup tier. Decide the group when it is built: the `a11y` group reads Hiccup, and the
style forms are read by `spade` and `focus-ring`.

<!-- SECTION:DESCRIPTION:END -->
