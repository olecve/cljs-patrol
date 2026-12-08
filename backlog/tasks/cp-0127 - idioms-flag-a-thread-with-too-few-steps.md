---
id: CP-0127
title: "idioms: flag a thread with too few steps"
status: Idea
priority: low
labels: ["idioms", "clj", "cljs"]
created_date: "2026-12-08"
updated_date: ""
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

<!-- SECTION:DESCRIPTION:END -->
