---
id: CP-0128
title: "reagent: flag an effect setup that ends in js/undefined"
status: Idea
priority: low
labels: ["reagent", "cljs"]
created_date: "2026-12-08"
updated_date: ""
references:
  - https://github.com/reagent-project/reagent/blob/v2.0.1/src/reagent/hooks.cljs
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

React requires an effect's setup to return a cleanup fn or `undefined`, so code written against React often ends the
setup with `js/undefined`. `reagent.hooks` treats any non-fn return value as "no cleanup", so the trailing form does
nothing:

```clojure
;; flagged
(hooks/use-effect
 (fn []
   (.play video)
   js/undefined)
 [src])

;; fix
(hooks/use-effect
 (fn []
   (.play video))
 [src])
```

### Fix

In the `reagent` group, report a setup fn whose last form is `js/undefined`, in a call that resolves to
`reagent.hooks/use-effect` or `use-layout-effect`. Leave React's own hooks through interop alone: there the return value
matters.

<!-- SECTION:DESCRIPTION:END -->
