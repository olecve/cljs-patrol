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
setup with `js/undefined`. `reagent.hooks` treats any non-fn return value as "no cleanup", so `nil` expresses the same
cleanup behavior:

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
   (.play video)
   nil)
 [src])
```

### Why

Replacing `js/undefined` with `nil` preserves no cleanup even when the preceding expression returns a function. Dropping
the trailing form could register that function as cleanup. Condition maps can observe the return value, so skip them.

### Fix

In the `reagent` group, report a directly supplied, single-arity, zero-argument `(fn [] ...)`, optionally named, or
zero-argument `#(do ...)` setup whose last form is `js/undefined`, in a call that resolves to `reagent.hooks/use-effect`
or `use-layout-effect`. Suggest replacing that form with `nil`.

### Left alone

Skip multi-arity functions, parameterized functions and bodies starting with a condition map. Skip member positions,
React interop and hooks named by an enclosing `with-redefs`, `with-redefs-fn` or `binding`. Skip `js/undefined` written
inside a reader conditional or splice, including wrappers removed by ClojureScript projection. Skip branches, unknown
setup bodies, quoted or discarded code and comments.

### Acceptance

- [x] Add `effect-returns-undefined` to the reagent group, in the cleanup tier with default level `:warning`.
- [x] Resolve both Reagent effect hooks through aliases and refers using the existing head resolver.
- [x] Read only directly supplied, single-arity, zero-argument `fn` or `#(do ...)` setups; inspect the last body form.
- [x] Leave React interop, other hooks, unknown setup bodies, branches, quoted and discarded code and comments alone.
- [x] Point findings at `js/undefined`, suggest replacing it with `nil`, and use the call as the stable baseline
      identity.
- [x] Cover flagged and left-alone shapes, `.cljc`, positions, baseline identities and `--list-rules` with tests.
- [x] Document flagged and fix examples and the left-alone boundaries; run the examples as tests.
- [x] Calibrate the reagent group on fixture and real codebases and inspect new findings for false positives.
- [x] Run focused tests, formatting, lint, file-access and own-source checks, mutation testing and the full suite.

<!-- SECTION:DESCRIPTION:END -->
