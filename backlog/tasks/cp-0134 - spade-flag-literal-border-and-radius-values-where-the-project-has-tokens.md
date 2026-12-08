---
id: CP-0134
title: "spade: flag literal border and radius values where the project has tokens"
status: Idea
priority: low
labels: ["spade", "cljs"]
created_date: "2026-12-08"
updated_date: ""
references: []
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

A style that writes its own border or corner radius drifts from the design system the project's tokens describe:

```clojure
;; flagged
(defclass card []
  {:border "1px solid #d0d5dd"
   :border-radius "6px"})

;; fix
(defclass card []
  {:border (str "1px solid " tokens/border-subtle)
   :border-radius tokens/radius-md})
```

### Fix

An opt-in rule, configured with the token namespaces (as `color-literal` is): report a `:border*` value with a literal
color, and a `:border-radius` with a literal length, in a `defclass` or `defattrs`. Off when no token namespace is
configured. Relates to CP-0069 (color literals) and CP-0076 (tokens used as whole values).

<!-- SECTION:DESCRIPTION:END -->
