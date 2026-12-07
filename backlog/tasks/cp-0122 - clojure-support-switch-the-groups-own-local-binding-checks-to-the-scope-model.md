---
id: CP-0122
title: "Clojure support: switch the groups' own local-binding checks to the scope model"
status: Idea
priority: medium
labels: ["core", "clj", "cljs"]
milestone: m-1
created_date: "2026-12-07"
updated_date: ""
references:
  - https://github.com/olecve/cljs-patrol/pull/208
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

Step 2 of the work started in CP-0113. `resolve-head` now asks one scope model, `heads/binding-scopes`, before any
import. Several groups still decide by themselves whether a name is a local, through `heads/locally-bound?` or
`heads/bound-below?`: `idioms`, `tests`, `reagent`, `a11y`, `spade`, `forbid-props` and `hiccup`. Those helpers keep the
old answer: any enclosing form that binds the name, whatever region the name sits in and on whichever platform.

```clojure
;; locally-bound? says yes for (map :a): the let binds map, but not in its own initializer
(let [map (map :a xs)]
  map)
```

### Why

Two answers to one question drift apart. A rule that asks `locally-bound?` can disagree with `resolve-head` on the same
call, so one rule reports a form another rule treats as local.

### Fix

Switch each caller to `binding-scopes` (or to `resolve-head`, where the caller only needs the head), one group per
commit, and keep the conservative policy of CP-0113: an uncertain scope is a local. When no caller is left, remove
`locally-bound?` and `bound-below?`, or keep them as thin wrappers over `binding-scopes`.

Some callers use the helpers to skip binding declarations themselves (a parameter name is not a value reference). Keep
that behavior explicitly, not through the old helper's over-approximation.

### Notes

- Compare every group with main on the test projects and the open-source calibration projects before and after each
  group; explain each difference.
- CP-0095 and CP-0116 depend on the `tests` group being switched.
- Mutation-test only the lines each round changes, with `-t` narrowed to the group's own tests.

<!-- SECTION:DESCRIPTION:END -->
