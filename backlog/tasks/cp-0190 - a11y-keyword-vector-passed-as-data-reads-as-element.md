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

- Use the vector's written children and its position in the call. Do not follow the called function.
- Treat `into`, `conj`, `cons`, `list`, `vector`, `render`, `render!`, `mount` and `mount!` as markup calls, by the
  unqualified name. A prefix such as `render-` is not enough: `render-views!` takes data. A render helper with another
  name loses the finding, which is safer than a false finding.
- A head that names a core macro or special form keeps the finding, qualified or not, so a `s/defn` body still counts.
- Apply the same decision to every a11y rule.

### Fix

The a11y vector handler checks for a keyword-only call argument alongside its re-frame data check. It leaves
`(render-views! [event] [:dialog])` alone and still reports the unnamed dialog in `(render! [:dialog])`. A nested
dialog, a returned dialog and a dialog bound to a local also keep their findings.

<!-- SECTION:DESCRIPTION:END -->

## Definition of Done

<!-- DOD:BEGIN -->

- [x] `[:dialog]` and `[:tab :dialog]` passed as data to a plain function call are left alone.
- [x] `[:dialog]` in a Hiccup position, or passed to `render!`, is still reported.
- [x] A regression test pins the reported shape.

<!-- DOD:END -->
