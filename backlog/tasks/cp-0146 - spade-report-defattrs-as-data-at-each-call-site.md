---
id: CP-0146
title: "spade: report defattrs-as-data at each call site"
status: Idea
assignee: []
created_date: "2026-12-14T10:00:00Z"
labels:
  - spade
dependencies: []
priority: low
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

`defattrs-as-data` reports a `defattrs` once, at its definition, for all of its calls that read the result as data. When
that finding is in a baseline, a new call that merges or reads the same `defattrs` gives no new finding:

```clojure
;; card-attrs is already in the baseline for this use
(defn card [props] [:div (merge (card-attrs) props)])

;; a later change adds another one: no new finding, the run passes
(defn compact-card [props] [:div (assoc (card-attrs) :role "group")])
```

A team that adopts the rule on a code base with existing findings only stops new `defattrs` from being misused, not new
misuses of the ones it already has.

### Fix

Report a finding at each call that reads the result as data, with the `defattrs` name in the message, so each misuse has
its own baseline identity. A `defattrs` whose calls are all fine stays unreported, as now.

- Baseline identity: the call site (file, enclosing top-level form, the call form), so that edits elsewhere in the file
  do not re-key it.
- Migration: baselines written before the change hold one entry per `defattrs`. On the next write, replace each such
  entry with the call-site entries of that `defattrs`, so that a baseline write after the upgrade does not need
  `--allow-new` for findings that were already accepted.
- The hint and the docs describe the fix at the call: `defclass` for the style, and the other props written next to
  `{:class (…)}`.

### Notes

Low priority: the rule already blocks every new `defattrs` that is read as data, and the gap only affects code bases
that keep a baseline of existing findings.

<!-- SECTION:DESCRIPTION:END -->

## Definition of Done

<!-- DOD:BEGIN -->

- [ ] #1 After merge, delete the branch locally and on GitHub, and remove its worktree when the work used one

<!-- DOD:END -->
