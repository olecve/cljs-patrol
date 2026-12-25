---
id: CP-0183
title: "reagent: opt-in rule that reports the :f> shorthand in favor of defc"
status: Done
assignee: []
created_date: "2026-12-24T12:00:00Z"
labels:
  - reagent
priority: low
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

Reagent 2.0 added `defc`, which defines a function component that works with hooks "without using them with the `:f>`
shortcut". A project that has moved to `defc` wants every component written that way, but nothing reports a `:f>` that
is left or added later.

```clojure
;; flagged
(defn- switch-inner [props]
  (let [[checked set-checked] (react/useState false)]
    [:button {:on-click #(set-checked (not checked))} (:label props)]))

(defn switch [props]
  [:f> switch-inner props])

;; fix
(defc switch [props]
  (let [[checked set-checked] (react/useState false)]
    [:button {:on-click #(set-checked (not checked))} (:label props)]))
```

Reagent does not deprecate `:f>`: its docs still use it in the hooks example. So the rule must not run unless a project
turns it on.

### Proposed

1. A rule `f-shorthand` in the `reagent` group, off by default. It reports a hiccup vector whose first element is `:f>`,
   with the hint "Define the component with `defc` and render it as `[component …]`."
2. Turning it on takes `:reagent/f-shorthand :warning` or `:error` in `:rules`.
3. Leave alone `:f>` inside a quote, a `#_` form, a reader conditional branch for another platform, and a string.

### Open questions

- Does the severity model allow a rule whose default level is `:off`? No rule does this yet. If not, gate it on a config
  key the way `forbid-props` is gated on `:forbid-props`.
- Should the hint name the `-inner` function, when the vector is the whole body of a `defn` that only wraps it?

### Fix

`f-shorthand` in the `reagent` group, tier `cleanup`, is the first opt-in rule: it defaults to `:off` and its rule page
says why. It reports a vector whose first item is `:f>`, once per vector, with a snippet of at most 120 characters, and
leaves alone quoted and discarded vectors, style declarations, the ns form, data `def`s, `(comment …)` forms, re-frame
vectors, `[:f> :keyword]` vectors, the tested values and test constants of `case` and `condp`, and reader conditional
branches for another platform. The hint names `defc`. The `-inner` question stays open.

<!-- SECTION:DESCRIPTION:END -->

## Definition of Done

<!-- DOD:BEGIN -->

- [x] With the rule off, a `:f>` vector gives no finding.
- [x] With the rule on, a `:f>` vector anywhere in hiccup gives one finding, and the cases under Proposed 3 give none.
- [x] Rule docs in `docs/rules/reagent.md` with a flagged, fix and left-alone example, and how to turn it on.

<!-- DOD:END -->
