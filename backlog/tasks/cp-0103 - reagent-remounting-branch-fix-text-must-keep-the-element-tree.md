---
id: CP-0103
title: "reagent: remounting-branch fix text must keep the element tree when content is blank"
status: Done
priority: high
labels: ["reagent", "cljs"]
created_date: "2026-12-03"
updated_date: "2026-12-03"
references: []
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

The `remounting-branch` rule suggests rendering the wrapper always and passing it maybe-blank content:

```clojure
[tooltip {:content (when blocked? reason)}
 child]
```

A tooltip implementation that returns its child unwrapped when its content is blank changes the element tree when the
content toggles. The focused child mounts again and loses focus: the bug the rule exists to prevent.

### Why

Following the fix text can leave the bug in place, and the rule no longer reports it.

### Fix

- Say in the fix text that the wrapper must keep the same element tree when its content is blank, for example a tooltip
  whose trigger always renders inside it.
- Optionally, with a configured list of tooltip components, also report `[tooltip {:content <maybe-blank>} <focusable>]`
  when the component is known to return its child unwrapped.

### Decisions

Settle these before starting:

- **Scope:** only the hint and docs text now, or also the configured tooltip check. Proposed: text only; file the check
  separately if it is wanted.

Plan: rewrite the `remounting-branch` suggestion and the fix in `docs/rules/reagent.md` to say that the wrapper must
keep the same element tree when its content is blank.

<!-- SECTION:DESCRIPTION:END -->
