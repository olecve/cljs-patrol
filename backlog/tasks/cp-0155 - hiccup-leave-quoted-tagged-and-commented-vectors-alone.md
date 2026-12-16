---
id: CP-0155
title: "hiccup: leave quoted, tagged and commented vectors alone"
status: Idea
assignee: []
created_date: "2026-12-16T18:00:00Z"
labels:
  - hiccup
dependencies: []
priority: low
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

The shared Hiccup check leaves a vector under `'` alone. It reads these vectors as elements, so every rule that uses it
can report data:

```clojure
(quote [:div {:tabIndex 1}])

#js [:div {:tabIndex 1}]

^{:example [:div {:tabIndex 1}]} []

(comment
  [:div {:tabIndex 1}])
```

`forbid-props` and `style-values` report all four.

### Open questions

- Is a vector in `comment` data? It is often an example that a person runs.
- Which tagged readers give data? `#js` does. A reader of the project can give Hiccup.

<!-- SECTION:DESCRIPTION:END -->

## Definition of Done

<!-- DOD:BEGIN -->

- [ ] #1 After merge, delete the branch locally and on GitHub, and remove its worktree when the work used one

<!-- DOD:END -->
