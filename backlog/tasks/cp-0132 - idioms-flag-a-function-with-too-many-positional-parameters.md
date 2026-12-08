---
id: CP-0132
title: "idioms: flag a function with too many positional parameters"
status: Idea
priority: low
labels: ["idioms", "clj", "cljs"]
created_date: "2026-12-08"
updated_date: ""
references: []
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

A function with many positional parameters is easy to call with two arguments swapped, and hard to read at the call
site:

```clojure
;; flagged
(defn send-invite [user-id team-id role expires-at notify?]
  …)

(send-invite user team "admin" in-a-week false)

;; fix
(defn send-invite [{:keys [user-id team-id role expires-at notify?]}]
  …)

(send-invite {:user-id user
              :team-id team
              :role "admin"
              :expires-at in-a-week
              :notify? false})
```

### Fix

A cleanup rule in the `idioms` group for `defn`, `defn-`, `fn` and `letfn` arities with more positional parameters than
a configurable limit (default 3; a rest parameter and a destructured map count as one). Leave alone protocol methods,
`defmethod`, and functions passed to a library that fixes the arity, such as a reducer or a comparator.

<!-- SECTION:DESCRIPTION:END -->
