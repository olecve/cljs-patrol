---
id: CP-0128
title: "reagent: flag an effect setup that ends in js/undefined"
status: Done
priority: low
labels: ["reagent", "cljs"]
created_date: "2026-12-08"
updated_date: "2026-12-14"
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

### Acceptance

- [x] Add `effect-returns-undefined` to the reagent group, in the cleanup tier with default level `:warning`.
- [x] Resolve both Reagent effect hooks through aliases and refers using the existing head resolver.
- [x] Read inline, named and multi-arity `fn` bodies and shorthand `#(do ...)` setups; inspect only the last body form.
- [x] Leave React interop, other hooks, unknown setup bodies, branches, quoted and discarded code and comments alone.
- [x] Point findings at `js/undefined`, suggest removing it, and provide a stable baseline identity.
- [x] Cover flagged and left-alone shapes, `.cljc`, positions, baseline identities and `--list-rules` with tests.
- [x] Document flagged and fix examples and the left-alone boundaries; run the examples as tests.
- [x] Calibrate the reagent group on fixture and real codebases and inspect new findings for false positives.
- [x] Run focused tests, formatting, lint, file-access and own-source checks, mutation testing and the full suite.

<!-- SECTION:DESCRIPTION:END -->
