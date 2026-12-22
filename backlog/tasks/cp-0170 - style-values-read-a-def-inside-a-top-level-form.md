---
id: CP-0170
title: "style-values: read a def inside a top-level form"
status: Idea
assignee: []
created_date: "2026-12-22T12:00:00Z"
labels:
  - style-values
priority: low
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

The style-values group reads only the `def` forms at the top level of a file. A `def` inside another form, such as `do`,
is not read. When such a `def` gives a name a second value, the first `def` still decides the value of the name:

```clojure
(ns app.parts)

(def dim app.tokens/half)

(do
  (def dim 0.3))
```

With `:allow #{app.tokens/half}` or `:allow #{app.tokens/*}`, `{:opacity app.parts/dim}` is allowed, but `dim` holds
`0.3`.

### Proposed

Count a `def` inside a top-level form as a `def` of its name. A name with such a `def` is then ambiguous: it is not an
alias of a listed token, and a use of it without a namespace is not followed.

<!-- SECTION:DESCRIPTION:END -->

## Definition of Done

<!-- DOD:BEGIN -->

- [ ] Tests cover a `def` inside `do`, and a `def` inside a form that may not run, such as `when`.
- [ ] Rule docs updated.

<!-- DOD:END -->
