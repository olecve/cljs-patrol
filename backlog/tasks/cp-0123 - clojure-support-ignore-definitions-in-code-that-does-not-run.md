---
id: CP-0123
title: "Clojure support: ignore definitions in code that does not run"
status: Idea
priority: low
labels: ["core", "clj", "cljs"]
milestone: m-1
created_date: "2026-12-07"
updated_date: ""
references:
  - https://github.com/olecve/cljs-patrol/pull/204
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

Step 3 of the work started in CP-0113, moved from that task.

A definition inside quoted code or core's `(comment …)` never runs, so it should not shadow a core name; a definition
inside an evaluated unquote does run. CP-0094 left this as on main. Cases to get right, from the same review rounds:

```clojure
;; core's comment: cond stays core's
(comment
  (def cond (fn [& xs] (count xs))))

;; an evaluated unquote runs: cond is shadowed
`[~(def cond (fn [& xs] (count xs)))]

;; a project function named comment runs its argument: cond is shadowed
(ns app
  (:refer-clojure :exclude [comment]))

(defn comment [x]
  x)

(comment
  (def cond (fn [& xs] (count xs))))

;; a qualified comment from another namespace runs its argument too
(ns app
  (:require
   [my.core :as m]))

(m/comment
  (def cond (fn [& xs] (count xs))))

;; a require inside an evaluated unquote changes the namespace
`~(require '[other :refer [cond]])
```

Walk nested syntax-quotes and unquotes once each: a first attempt visited each nested unquote again for every enclosing
syntax-quote, and time grew exponentially with the nesting depth.

### Fix

Decide which forms do not run (quote, syntax-quote outside an unquote, core's `comment`, `#_`) by resolving their heads,
so a project's own `comment` runs its body. Apply the result where core shadowing is computed: a definition that does
not run does not shadow a core name. Keep the policy of CP-0113: when it is unclear whether a form runs, treat its
definitions as running (they shadow), which can only lose a finding.

<!-- SECTION:DESCRIPTION:END -->
