---
id: CP-0110
title: "spade: suggest :composes for a style that repeats another"
status: Idea
priority: medium
labels: ["spade", "cljs"]
created_date: "2026-12-04"
updated_date: "2026-12-04"
references: []
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

A `defattrs` or `defclass` whose style map holds every entry of another style in the same namespace repeats it. Spade
can compose the other style instead, for both `defattrs` and `defclass`.

```clojure
;; flagged: card-style repeats every entry of panel-style
(defattrs panel-style []
  {:display :flex
   :gap "8px"})

(defattrs card-style []
  {:display :flex
   :gap "8px"
   :border "1px solid"})

;; fix
(defattrs card-style []
  {:composes [(panel-style)]
   :border "1px solid"})
```

Left alone:

```clojure
;; only one entry shared
(defattrs row-style []
  {:display :flex})

(defattrs list-style []
  {:display :flex
   :margin 0})
```

A style in another namespace is also left alone.

### Why

Two copies of the same entries drift apart: a change to the shared look lands in one style and not the other. Composing
says the relation once.

### Fix

Report a style whose main map contains every key and value of another style's main map in the same namespace, when they
share at least two entries. The hint names the style to compose and the entries to drop.

### Decisions

Settle these before starting:

- **Different value:** an entry with the same key and a different value blocks the match. Proposed: yes; the styles then
  only look alike.
- **Parameterized styles:** compare only styles without parameters, or styles whose entries do not use their parameters.
  Proposed: start with styles without parameters.
- **Nested selectors:** compare only the main map; a style with its own nested selectors can still compose the other.
- **Several candidates:** when more than one style is contained, suggest the largest one.

<!-- SECTION:DESCRIPTION:END -->
