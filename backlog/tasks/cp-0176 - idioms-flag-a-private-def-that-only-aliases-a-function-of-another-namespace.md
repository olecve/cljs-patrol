---
id: CP-0176
title: "idioms: flag a private def that only aliases a function of another namespace"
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

A private `def` whose value is a function of another namespace adds a second name for the same function. It hides the
real source from navigation and from readers.

```clojure
;; flagged
(def ^:private format-price money/format-price)

(defn price-label [item] (format-price (:price item)))

;; fix
(defn price-label [item] (money/format-price (:price item)))
```

### Proposed

Report a `def` with `^:private`, or a `def-`, whose whole value is a qualified symbol that resolves through the `ns`
form to a var declared with `defn` or `defn-` in the run.

Left alone:

```clojure
;; a value, such as a design token: a short local name for a token is a common pattern
(def ^:private gap spacing/m)

;; a target the run does not declare, such as a library function
(def ^:private parse js/JSON.parse)
```

### Open questions

- Whether a public `def` is reported too. Proposed: no, since it can be part of the namespace's API.

<!-- SECTION:DESCRIPTION:END -->

## Definition of Done

<!-- DOD:BEGIN -->

- [ ] Tests cover a function target, a value target, a target outside the run, and a public `def`.
- [ ] Rule docs updated.

<!-- DOD:END -->
