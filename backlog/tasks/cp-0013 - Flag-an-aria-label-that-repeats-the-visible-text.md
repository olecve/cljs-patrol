---
id: CP-0013
title: "Flag an aria-label that repeats the visible text"
status: Next
labels: ["a11y", "cljs"]
created_date: ""
updated_date: "2026-11-27"
references: []
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

An :aria-label equal to the element's only visible text is redundant. It overrides the content-derived name and drifts
from the visible text when one of them changes later.

### Why

Needs CP-0004 so the rule can see text inside same-file components; without it the rule would push authors the wrong
way.

### Flagged

```clojure
[:button {:aria-label "Save" :on-click f} "Save"]
[:button {:aria-label label} [item-caption {:label label}]]
```

### Fix

```clojure
[:button {:on-click f} "Save"]
```

### Left alone

```clojure
[:button {:aria-label "Save draft"} "Save"]   ; adds words
[:button {:aria-label "Close"} [icons/x]]     ; icon-only content
```

### Notes

Also detect aria-label values that duplicate a configured field component's label, as in [field {:label "Notes"}
[textarea {:aria-label "Notes"}]]. With :label-components the rule can see the field label, so it could flag this case
too.

### Order

Do after CP-0015. Read the accessible text through the shared reader that CP-0015 adds, not a reader of its own.

<!-- SECTION:DESCRIPTION:END -->
