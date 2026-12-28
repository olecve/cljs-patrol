---
id: CP-0190
title: "a11y: a vector of keywords passed as data reads as an element in missing-accessible-name"
status: Done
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

### Decisions

- The call-name guess was tried and dropped because it lost findings for render helpers it did not know.
- Let users list data-taking functions under `:a11y :data-calls`. An empty set keeps the default checks.
- Match fully qualified symbols and namespace wildcards. Resolve aliases, referred names and same-file definitions.
- Treat each direct vector argument and its contents as data for every a11y rule.

### Fix

With `app.core/render-views!` configured, a call to the private helper in `app.core` can pass `[:dialog]` or
`[:img :src]` as data. The same setting covers calls through a require alias or a referred name. A dialog passed to an
unlisted helper still produces a finding, including the inner call in `(render-views! [event] (wrap [:dialog]))`.

<!-- SECTION:DESCRIPTION:END -->

## Definition of Done

<!-- DOD:BEGIN -->

- [x] `[:dialog]` and `[:tab :dialog]` passed as data to a configured function are left alone.
- [x] `[:dialog]` in a Hiccup position, or passed to `render!`, is still reported.
- [x] A regression test pins the reported shape.

<!-- DOD:END -->
