---
id: CP-0127
title: "idioms: flag a thread with too few steps"
status: Done
priority: low
labels: ["idioms", "clj", "cljs"]
created_date: "2026-12-08"
updated_date: "2026-12-10"
references: []
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

The other side of `nested-call-chain`: a `->` or `->>` with fewer steps than `:min-calls` reads more simply nested.

```clojure
;; flagged
(-> rows count inc)

;; fix
(inc (count rows))
```

### Fix

A new rule in the `idioms` group, cleanup tier, using the same step counting and `:min-calls` as `nested-call-chain`
(and the higher-order weight of CP-0126 when set), so the two rules never disagree on one form. Leave alone a thread
whose steps write their own arguments in a way nesting would make harder to read, such as an `as->` or a `cond->` step.

### Acceptance

- [x] Shared weighted call counting with default weight 1 and resolved core function weights.
- [x] Rule documentation and executable examples cover both weights.
- [x] Scenario tests cover conservative exclusions, baseline identity and reader views.
- [x] Thread and nested rewrites share a threshold and satisfy the invariant table.

### Implementation note

Implemented `:higher-order-weight` and cleanup rule `short-thread` with shared nested-chain run counting. The thread
rule preserves scope while expanding a thread and rejects uncertain heads or source forms.

<!-- SECTION:DESCRIPTION:END -->
