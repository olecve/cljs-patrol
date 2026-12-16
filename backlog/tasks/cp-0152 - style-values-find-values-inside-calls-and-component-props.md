---
id: CP-0152
title: "style-values: find values inside calls and component props"
status: Done
assignee: []
created_date: "2026-12-16T11:00:00Z"
labels:
  - style-values
dependencies: []
priority: low
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

`unlisted-style-value` reads only the maps written directly in a Spade declaration. Raw values in other places pass:

```clojure
;; 1. not flagged: a step of a thread
(defclass latch-tone [{:keys [latched?]}]
  (cond-> {:display :flex}
    latched? (assoc :opacity "0.45")))

;; 2. not flagged: a map in a call
(defclass plinth-tone [hoisted?]
  (merge {:display :flex}
         (when hoisted? {:opacity 0.7})))

;; 3. not flagged: the body of a media query
(defattrs glow-tone []
  {:width "40%"}
  (at-media {:prefers-reduced-motion :reduce}
            {:opacity 0.6}))

;; 4. not flagged: a prop of a component, in a data map
(def stage->symbol
  {:waiting [glyphs/spinner {:size "16px" :opacity "0.45"}]})
```

Cases 1 to 3 are inside a style declaration. In case 4, nothing in the data map says that `:opacity` is a style: a chart
option can have the same key and need a plain number.

[ADR 0019](../../docs/adr/0019-allow-listed-values-for-style-properties.md) defers these places on purpose. How to find
them without false positives is open.

### Concerns

- **A media query is also a map.** With an entry for `:max-width`, a rule that reads every map in `at-media` reports the
  query itself.
- **Not every argument is a style.** The tests of `cond->` and the arguments of other calls can hold maps and numbers
  that are not style values.
- **A local can have the name of a core function.** A parameter named `merge` is not `clojure.core/merge`. The rule
  resolves the heads of branch forms for this reason.
- **A data map gives no evidence.** To report case 4, the rule must know which components pass the prop on to a style. A
  Hiccup `:style` map is easier to recognize, but ADR 0019 defers it too, because a data vector can look like Hiccup.
- **Baseline identity.** The identity holds the selector path. A value found in a call needs an identity that stays the
  same when other code in the call changes.
- **More findings after an upgrade.** Reading more places adds findings in a project that already uses the rule, so its
  baseline run can fail after the upgrade.
- **ADR 0019 is accepted.** A change of what the rule reads needs a new ADR.

### Open questions

- How common is each case? Count them in a few projects first. A rare case can stay with review.
- Are cases 1 to 3 worth doing without case 4?
- For case 4, is a list of components in the config acceptable, or does it stay with review?

### Decision

[ADR 0020](../../docs/adr/0020-read-style-values-in-calls-shared-styles-and-props.md) answers the open questions.

<!-- SECTION:DESCRIPTION:END -->

## Definition of Done

<!-- DOD:BEGIN -->

- [ ] #1 After merge, delete the branch locally and on GitHub, and remove its worktree when the work used one

<!-- DOD:END -->
