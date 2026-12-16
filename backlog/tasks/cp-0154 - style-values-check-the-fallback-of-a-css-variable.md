---
id: CP-0154
title: "style-values: check the fallback of a CSS variable"
status: Done
assignee: []
created_date: "2026-12-16T13:00:00Z"
labels:
  - style-values
dependencies: []
priority: medium
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

`unlisted-style-value` compares a `var(…)` string as a whole. A config must list each variable, although the fallback is
already on the list:

```clojure
{:style-values
 [{:properties #{:opacity}
   :allow #{0 1 "var(--panel-shown, 0)" "var(--latch-shown, 1)"}
   :message "Use an app.tokens/opacity-* token."}]}
```

### Decision

Check the fallback, as [ADR 0020](../../docs/adr/0020-read-style-values-in-calls-shared-styles-and-props.md) says.

<!-- SECTION:DESCRIPTION:END -->

## Definition of Done

<!-- DOD:BEGIN -->

- [ ] #1 After merge, delete the branch locally and on GitHub, and remove its worktree when the work used one

<!-- DOD:END -->
