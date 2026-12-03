---
id: CP-0109
title: "tests: flag assertion messages mixed within one deftest"
status: Idea
priority: medium
labels: ["tests", "clj", "cljs"]
created_date: "2026-12-03"
updated_date: "2026-12-03"
references: []
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

Some `is` forms in a `deftest` carry a message and others do not. The assertions without one fail with no hint of what
they check, while the test shows that its author writes messages.

```clojure
;; flagged
(deftest expand-all-opens-every-step
  (click-expand-all!)
  (is (every? step-open? ["Intro" "Body"])
      "every step opens")
  (is (some #(= {:event "expand-all"} %) @events)))

;; fix
(deftest expand-all-opens-every-step
  (click-expand-all!)
  (is (every? step-open? ["Intro" "Body"])
      "every step opens")
  (is (some #(= {:event "expand-all"} %) @events)
      "tracks the expand-all event"))
```

Left alone:

```clojure
;; no assertion has a message
(deftest sum-adds
  (is (= 3 (sum 1 2)))
  (is (= 0 (sum))))
```

### Why

Only the mix is reported, so a codebase that never writes messages raises nothing. Where messages are the habit, the one
without a message is the one a failure report leaves unexplained.

### Fix

Report each `is` without a message in a `deftest` where at least one other `is` has one. Use the tests group's existing
reading of `is` heads, including `:lint-as` wrapper macros.

### Decisions

Settle these before starting:

- **Scope:** the whole `deftest`, or each `testing` block. Proposed: the whole `deftest`, since `testing` blocks share
  one author and one habit.
- **Other assertion forms:** `is` only, or also `are` and `thrown?` forms inside `is`. Proposed: `is` only; `thrown?`
  inside `is` counts as an `is`.
- **Tier:** cleanup.

<!-- SECTION:DESCRIPTION:END -->
