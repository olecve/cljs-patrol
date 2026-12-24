---
id: CP-0183
title: "reagent: opt-in rule that reports the :f> shorthand in favor of defc"
status: To Do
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

<!-- SECTION:DESCRIPTION:END -->

## Definition of Done

<!-- DOD:BEGIN -->

- [ ] With the rule off, a `:f>` vector gives no finding.
- [ ] With the rule on, a `:f>` vector anywhere in hiccup gives one finding, and the cases under Proposed 3 give none.
- [ ] Rule docs in `docs/rules/reagent.md` with a flagged, fix and left-alone example, and how to turn it on.

<!-- DOD:END -->
