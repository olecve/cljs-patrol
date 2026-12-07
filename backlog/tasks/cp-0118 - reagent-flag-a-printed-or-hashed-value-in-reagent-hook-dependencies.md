---
id: CP-0118
title: "reagent: flag a printed or hashed value in Reagent hook dependencies"
status: Idea
priority: low
labels: ["reagent", "cljs"]
created_date: "2026-12-07"
updated_date: ""
references:
  - https://github.com/reagent-project/reagent/blob/v2.0.1/src/reagent/hooks.cljs
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

A dependency written as `(pr-str value)` in a `reagent.hooks` hook does nothing that `value` does not:

```clojure
;; flagged
(hooks/use-effect
 (fn []
   (fetch-results! filters))
 [(pr-str filters)])

;; fix
(hooks/use-effect
 (fn []
   (fetch-results! filters))
 [filters])
```

Since Reagent 2.0, `use-effect`, `use-layout-effect`, `use-memo` and `use-callback` pass their dependencies through
`use-clj-deps`, which compares the new vector with the stored one by Clojure `not=`. A map or vector in the dependencies
already counts as changed only when its value changes.

### Why

The printed form costs a full print of the value on every render, and it reads as a workaround for a problem the hook no
longer has. `hash` and `str` have the same shape; `hash` can also miss a change when two values collide.

### Fix

In the `reagent` group, report a `pr-str`, `prn-str`, `str` or `hash` call written directly in the dependency vector of
a call that resolves to `reagent.hooks/use-effect`, `use-layout-effect`, `use-memo` or `use-callback`. Hint: pass the
value itself; the hook compares dependencies by value.

### Left alone

- React's own hooks through interop (`react/useEffect`, `(.useEffect react …)`): they compare by `Object.is`, so a
  string key is a legitimate way to compare a Clojure value there.
- A call whose head resolves elsewhere, a local named `use-effect`, and a dependency vector built outside the call.
- `(str id)` of a value that is not a collection is cheap, but it still compares the same as `id`; report it too, with
  the same hint.

### Notes

Check `use-clj-deps` again at the Reagent version the tests pin before writing the rule; it was read at the v2.0.1 tag.

<!-- SECTION:DESCRIPTION:END -->
