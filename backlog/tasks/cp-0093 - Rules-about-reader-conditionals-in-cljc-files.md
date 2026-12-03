---
id: CP-0093
title: "Rules about reader conditionals in .cljc files"
status: Idea
labels: ["core", "clj"]
milestone: m-1
created_date: "2026-11-28"
updated_date: "2026-11-28"
references: []
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

Nothing checks the reader conditionals themselves. Mistakes in them only show when the other platform builds:

```clojure
(defn now [] #?(:clj (System/currentTimeMillis)))  ;; no :cljs branch, so nil in ClojureScript
#?(:clj a :clj b)                                 ;; the second :clj branch is never read
```

### Why

`.cljc` files hold code for both platforms, and a missing branch is a quiet bug on one of them.

### Fix

Add rules that read the written reader conditionals of `.cljc` files: a branch missing for a platform the namespace is
for (CP-0092), a duplicate feature, and `#?@` outside a collection. They apply only to `.cljc` files, whatever the
platform tags.

### Notes

An idea: check first what clj-kondo already reports, so the rules do not repeat it.

<!-- SECTION:DESCRIPTION:END -->
