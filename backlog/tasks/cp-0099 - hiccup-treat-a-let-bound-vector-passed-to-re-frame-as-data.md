---
id: CP-0099
title: "hiccup: treat a vector bound in a let and passed to re-frame as data"
status: Done
labels: ["reagent", "a11y", "cljs"]
created_date: "2026-12-02"
updated_date: "2026-12-02"
references: []
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

A re-frame event or effect vector whose head is a plain keyword can look like Hiccup. When the vector is bound in a
`let` and then passed to a re-frame call, the Hiccup rules read it as a view:

```clojure
;; reported by img-alt-missing, though nothing renders
(let [event [:img {:src "x"}]]
  (rf/dispatch event))

;; reported by inline-handler-logic, though nothing renders
(let [event [:select {:on-success (fn []
                                    (save)
                                    (close))}]]
  (rf/dispatch event))
```

`hiccup/re-frame-vector?` recognizes a vector passed to `rf/dispatch` directly, but not one that reaches the call
through a local binding. The `a11y` rules also report a vector passed to `rf/dispatch` directly:

```clojure
;; reported by img-alt-missing
(rf/dispatch [:img {:src "x"}])
```

### Why

A finding on data the code never renders is a false finding, and the fix it asks for changes an event payload.

### Fix

- In `hiccup/re-frame-vector?`, follow a `let` binding: a vector bound to a local whose only uses are re-frame calls or
  effect slots is data.
- Use `re-frame-vector?` in the `a11y` rules, as `inline-handler-logic` does, so a vector passed directly to a re-frame
  call is data there too.
- Leave alone a bound vector that is also rendered.

### Notes

Event ids written as namespaced keywords (`::events/save`) never look like Hiccup, so code that follows that convention
is not affected.

<!-- SECTION:DESCRIPTION:END -->
