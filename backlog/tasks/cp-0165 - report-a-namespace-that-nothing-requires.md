---
id: CP-0165
title: "Report a namespace that nothing requires"
status: To Do
assignee: []
created_date: "2026-12-18T15:00:00Z"
labels:
  - dead-code
priority: low
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

When the last used `def` of a namespace goes, the namespace can stay behind with no caller. cljs-patrol reports unused
styles, subscriptions and events, but not a namespace that no file requires:

```clojure
(ns app.crate.edges
  (:require [app.tokens :as tokens]))

(def edge (str "1px solid " tokens/ink-50))
```

No other file requires `app.crate.edges` or names it in a string.

Add a rule, `unrequired-namespace`, that is off until its entry points are configured. Tier `cleanup`, `:warning` when
on.

### Flagged

A namespace in the run that no other file of the run requires, uses or names in a string, and that no configured entry
point matches.

### Fix

Delete the namespace, or require it where it is used.

### Left alone

- Namespaces that the config names as entry points, by name or pattern: `main` namespaces, test runners, story
  namespaces, and namespaces that a build loads as modules or lazily.
- Test files, by `:tests :paths`.
- A namespace named in a string or a quoted symbol anywhere in the run, such as a lazy load or a `requiring-resolve`.

### Open questions

- A `.cljc` namespace that only `.clj` code requires, when the run reads only `.cljs`.
- Whether this belongs in the PR gate, or only in a full scan, since a run over part of a project sees false findings.
- Which group: a new one for dead code, or next to the unused style, subscription and event rules.

<!-- SECTION:DESCRIPTION:END -->

## Definition of Done

<!-- DOD:BEGIN -->

- [ ] #1 After merge, delete the branch locally and on GitHub, and remove its worktree when the work used one

<!-- DOD:END -->
