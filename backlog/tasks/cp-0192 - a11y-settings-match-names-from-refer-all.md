---
id: CP-0192
title: "a11y: match names from :refer :all and :use in :data-calls and :component-aliases"
status: To Do
assignee: []
created_date: "2026-12-28T18:00:00Z"
labels:
  - a11y
priority: low
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

The a11y settings `:data-calls` and `:component-aliases` look up a call head with the two-argument
`parser/resolve-full-symbol`, which passes no candidates. A name that comes in through `:refer :all` or `:use` then
never matches an entry, so the setting does nothing for it:

```clojure
;; config {:a11y {:data-calls #{app.test-helpers/*}}}
(ns app.core-test
  (:require [app.test-helpers :refer :all]))

(record! [:dialog]) ; still reported: missing-accessible-name
```

The finding stays, so this never causes a false finding. The docs for `:data-calls` say these names are not matched.

### Proposed

Pass the setting's entries as candidates, and let a `:refer :all` or `:use` namespace match a `some.ns/*` entry. Keep
`:exclude` and `:rename` working. Apply it to both settings in one change, since they share the lookup.

### Open questions

- A bare name can be both a local `defn` and a name from `:refer :all`. Which wins, and does it match Clojure's own
  resolution?

<!-- SECTION:DESCRIPTION:END -->

## Definition of Done

<!-- DOD:BEGIN -->

- [ ] A call through `:refer :all` or `:use` matches an exact entry and a `some.ns/*` entry, in both settings.
- [ ] `:exclude` still keeps a name out.
- [ ] The `:data-calls` docs drop the sentence about `:refer :all` and `:use`.

<!-- DOD:END -->
