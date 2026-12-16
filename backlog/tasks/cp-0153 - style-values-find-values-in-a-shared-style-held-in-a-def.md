---
id: CP-0153
title: "style-values: find values in a shared style held in a def"
status: Done
assignee: []
created_date: "2026-12-16T12:00:00Z"
labels:
  - style-values
dependencies: []
priority: low
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

A project can keep a shared style in a plain `def` and put its name in several Spade declarations.
`unlisted-style-value` reads only the maps written in the declaration, so a raw value in the shared style passes:

```clojure
(def bare-lever
  (list {:background :none
         :cursor :pointer}
        [:&:disabled {:opacity 0.5}])) ; not flagged

(defclass lever-tone []
  bare-lever
  {:display :flex})
```

This gap matters more than one missed value. Every style that uses the shared one gets the raw value, and people copy
the shared one as an example.

CP-0152 covers values in calls and component props. This task is about a style in another top-level form.

### Concerns

- **A `def` alone is not evidence.** A data map, such as a chart option, can have the same key and need a plain number.
  The evidence is the use: the name stands in the body of a Spade declaration.
- **The use can be in another file.** The rule then needs every file before it can report, and a run on a part of the
  project can miss the use.
- **One `def`, two uses.** The same map can be a style in one place and data in another.
- **The shape varies.** The value can be a map, a `list` of maps and selectors, or a call that builds them.
- **Baseline identity.** The finding belongs to the `def`, so it must be reported once, and not once for each style that
  uses it.
- **More findings after an upgrade.** A project that already uses the rule can get new findings.
- **ADR 0019 is accepted.** A change of what the rule reads needs a new ADR.

### Open questions

- How common is this shape? Count it in a few projects first.
- Is it enough to follow a name in the same file, or do most uses cross files?
- Can the Spade rules that already follow a style across files share their lookup?

### Decision

[ADR 0020](../../docs/adr/0020-read-style-values-in-calls-shared-styles-and-props.md) answers the open questions.

<!-- SECTION:DESCRIPTION:END -->

## Definition of Done

<!-- DOD:BEGIN -->

- [ ] #1 After merge, delete the branch locally and on GitHub, and remove its worktree when the work used one

<!-- DOD:END -->
