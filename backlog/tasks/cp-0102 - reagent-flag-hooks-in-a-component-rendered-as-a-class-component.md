---
id: CP-0102
title: "reagent: flag hooks in a component that Reagent renders as a class component"
status: Idea
priority: high
labels: ["reagent", "cljs"]
created_date: "2026-12-03"
updated_date: "2026-12-03"
references: []
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

A function that calls React hooks must render as a function component: `defc`, or `[:f> f …]`. A plain `defn` rendered
as `[f …]` becomes a class component, and the first hook call throws at runtime.

```clojure
;; flagged
(defn toggle [{:keys [label]}]
  (let [[on? set-on] (use-state false)]
    [:button {:on-click #(set-on (not on?))
              :type "button"}
     label]))

(defn panel []
  [:div
   [toggle {:label "Details"}]])

;; fix
(defc toggle [{:keys [label]}]
  (let [[on? set-on] (use-state false)]
    [:button {:on-click #(set-on (not on?))
              :type "button"}
     label]))
```

Left alone:

```clojure
;; a custom hook, called as a function inside a component
(defn use-open-state []
  (use-state false))
```

### Why

The component throws as soon as it renders. A test that never renders it does not catch it.

### Fix

Report a `defn` whose body calls a hook (`reagent.hooks/use-*`, `react/use*`) and that appears as the head of a Hiccup
vector anywhere in the run. The hint asks for `defc`. Resolve hook heads through the namespace's imports.

Second shape, from an idea parked earlier: `[:f> toggle …]` works, but `defc` says it once at the definition. Report
`[:f> f …]` where `f` is a project `defn`, with the hint to make it a `defc` and render it as `[f …]`. Decide whether
that shape is a separate, deprecations-tier rule.

### Notes

The evidence is cross-file: the definition and the render site are often in different namespaces. Check the target
codebase's spelling of `defc` before writing the hint.

### Decisions

Settle these before starting:

- **Custom hooks:** count only direct hook calls, or also one level of `use-*` helpers that call hooks. Proposed: one
  level.
- **`[:f> f …]` → `defc`:** a separate rule in the deprecations tier, in a later PR. Proposed: yes.
- **`defc` spelling:** a config key for the function-component macros, such as `:component-macros`.
- **Both forms:** a `defn` rendered both as `[f]` and as `[:f> f]` is reported once, at the `defn`.

Plan: declarations are `defn`s that call hooks, resolved through imports; usages are Hiccup heads that resolve to them;
report at the `defn`. This is the first rule that joins definitions to render sites, which CP-0100 makes possible.

<!-- SECTION:DESCRIPTION:END -->
