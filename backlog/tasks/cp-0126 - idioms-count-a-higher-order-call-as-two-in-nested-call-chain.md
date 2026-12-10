---
id: CP-0126
title: "idioms: optionally count a higher-order call as two in nested-call-chain"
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

Some style guides count a higher-order call (one that takes a function, such as `map`, `filter`, `reduce`) as two steps,
because it hides a step inside its function argument. With that count, a two-call chain whose inner call is higher-order
reads better threaded:

```clojure
;; 1 + 2 = 3 under that count: thread it
(distinct (map :country rows))

;; fix
(->> rows (map :country) distinct)
```

`nested-call-chain` counts calls only, so it leaves this alone with the default `:min-calls` of 3.

### Fix

A config option, for example `:idioms {:higher-order-weight 2}`, that counts a call to a known higher-order core
function as two toward `:min-calls`. Default 1 keeps today's behavior. List the counted functions in the rule doc.

### Acceptance

- [x] Shared weighted call counting with default weight 1 and resolved core function weights.
- [x] Rule documentation and executable examples cover both weights.
- [x] Scenario tests cover conservative exclusions, baseline identity and reader views.
- [x] Thread and nested rewrites share a threshold and satisfy the invariant table.

### Implementation note

Implemented `:higher-order-weight` and cleanup rule `short-thread` with shared nested-chain run counting. The thread
rule preserves scope while expanding a thread and rejects uncertain heads or source forms.

<!-- SECTION:DESCRIPTION:END -->
