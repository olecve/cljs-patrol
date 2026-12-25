---
id: CP-0190
title: "a11y: a vector of keywords passed as data reads as an element in missing-accessible-name"
status: To Do
assignee: []
created_date: "2026-12-25T18:00:00Z"
labels:
  - a11y
  - false-positive
priority: medium
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

`missing-accessible-name` (0.0.82) reads a vector of view keys as a `:dialog` element when the vector is an argument to
a plain function call:

```clojure
(defn- render-views! [response views]
  (let [view->element {:dialog [modal]
                       :tab [tab]}]
    (render! (into [:<>] (map view->element) views))))

(deftest dialog-is-named
  (render-views! [event] [:dialog]))   ; reported: [:dialog] missing-accessible-name
```

`[:tab :dialog]` in the same file is not reported, because its first element is not a tag the rule names. Passing
`#{:dialog}` works around the finding.

### Proposed

Leave alone a vector whose elements are all bare keywords, and that has no props map and no children, when it is an
argument of a call that does not render it. Such a vector is data.

### Open questions

- Which calls render their argument? `render!`, a component call and a Hiccup position must keep the finding:
  `(render! [:dialog])` is an unnamed dialog. Is "not in a Hiccup position and not an argument of a known render call"
  enough, or should the rule look only at the element's shape?
- Does the same reading affect other a11y rules that match on the tag alone?

<!-- SECTION:DESCRIPTION:END -->

## Definition of Done

<!-- DOD:BEGIN -->

- [ ] `[:dialog]` and `[:tab :dialog]` passed as data to a plain function call are left alone.
- [ ] `[:dialog]` in a Hiccup position, or passed to `render!`, is still reported.
- [ ] A regression test pins the reported shape.

<!-- DOD:END -->
