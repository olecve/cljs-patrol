---
id: CP-0105
title: "typography: flag a font token next to properties that override it"
status: Idea
priority: medium
labels: ["typography", "cljs"]
created_date: "2026-12-03"
updated_date: "2026-12-03"
references: []
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

A style that uses a design-system font token and then overrides its weight, size, line height or case invents a variant
the design system does not have. `mixed-token-groups` compares tokens with each other, not with hand-written properties.

```clojure
;; flagged
(defclass label-style []
  {:font tokens/label-small-font
   :font-weight 600})

(defclass caption-style []
  {:font tokens/label-small-font
   :font-size "11px"
   :text-transform :uppercase})

;; fix: a token group with that look
(defclass label-style []
  {:font tokens/label-medium-font
   :letter-spacing tokens/label-medium-letter-spacing})
```

Left alone:

```clojure
;; a token with layout properties
(defclass label-style []
  {:font tokens/label-small-font
   :white-space :nowrap})
```

### Why

Each override is a one-off type style. Over time the design system's scale stops describing what the product shows.

### Fix

Report a style map with a value from the configured font token family and any of `:font-size`, `:font-weight`,
`:line-height`, `:text-transform` or `:font-family`. The token family is a config pattern (for example `tokens/*-font`),
and the overriding keys are configurable with that default. Off unless the pattern is configured.

<!-- SECTION:DESCRIPTION:END -->
