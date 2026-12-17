---
id: CP-0158
title: "a11y: let a label name only its first control"
status: Idea
assignee: []
created_date: "2026-12-17T09:00:00Z"
labels:
  - a11y
dependencies: []
priority: medium
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

A `<label>` without `for` names only the first control inside it. `missing-accessible-name` takes every control inside a
label as named, so it misses the second one.

### Why

A screen reader announces the second field with no name. A pair of fields under one label is a common way to write a
range.

### Flagged

```clojure
;; the second input has no name
[:label "Range"
 [:input {:type "date"}]
 [:input {:type "date"}]]
```

### Fix

```clojure
[:fieldset
 [:legend "Range"]
 [:input {:aria-label "From" :type "date"}]
 [:input {:aria-label "To" :type "date"}]]
```

### Left alone

```clojure
;; one control for each branch
[:label "Notes"
 (if long?
   [:textarea {:rows 5}]
   [:input {:type "text"}])]
```

### Notes

- The rule does the same for `:textarea`, so this is not new with `:input` and `:select`.
- A component before the control may render the first control. Leave the control alone then.
- A label with `for` names the control with that id, and no other.

### Links

- [HTML: the label element](https://html.spec.whatwg.org/multipage/forms.html#the-label-element)

<!-- SECTION:DESCRIPTION:END -->

## Definition of Done

<!-- DOD:BEGIN -->

- [ ] #1 After merge, delete the branch locally and on GitHub, and remove its worktree when the work used one

<!-- DOD:END -->
