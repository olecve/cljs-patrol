---
id: CP-0175
title: "idioms: flag an abbreviated binding name from a configured list"
status: Idea
assignee: []
created_date: "2026-12-22T19:00:00Z"
labels:
  - idioms
priority: low
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

Short names such as `i`, `m`, `idx` or `opts` in `let`, `fn` and `loop` bindings make a longer function hard to follow.

```clojure
;; flagged
(keep-indexed (fn [i m] (when (:start m) i)) markers)

;; fix
(keep-indexed (fn [index marker] (when (:start marker) index)) markers)
```

### Proposed

A rule that is off by default, with a configured map from the short name to the full name, in the way `forbid-props`
takes its list:

```clojure
{:abbreviated-bindings {"i" "index"
                        "idx" "index"
                        "m" "marker or map"
                        "opts" "options"}}
```

The hint gives the full name. Destructured keys follow the key name, so `{:keys [opts]}` is not reported: the fix there
is the map key, not the binding.

### Not in scope

A binding that shadows a `clojure.core` function, such as `key` or `count`. clj-kondo reports it with `:shadowed-var`.

### Open questions

- Whether a one-line `fn` or `#(…)` is left alone, since a short body keeps a short name readable.
- Whether `_`-prefixed names are left alone. Proposed: yes.

<!-- SECTION:DESCRIPTION:END -->

## Definition of Done

<!-- DOD:BEGIN -->

- [ ] Tests cover `let`, `fn`, `loop` and `doseq` bindings, destructuring, and a name not on the list.
- [ ] Rule docs updated, with the config.

<!-- DOD:END -->
