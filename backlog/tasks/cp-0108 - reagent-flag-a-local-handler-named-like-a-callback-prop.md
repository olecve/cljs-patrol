---
id: CP-0108
title: "reagent: flag a local handler named like a callback prop"
status: Idea
priority: medium
labels: ["reagent", "cljs"]
created_date: "2026-12-03"
updated_date: "2026-12-03"
references: []
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

`on-<event>` names a component's own callback prop. The code that renders the component and passes it a function names
that function `handle-<event>`. A `let` binding named `on-<event>` that holds a handler blurs the two sides.

```clojure
;; flagged
(let [on-value-change (fn [value]
                        (save! value))]
  [accordion {:on-value-change on-value-change}])

;; fix
(let [handle-value-change (fn [value]
                            (save! value))]
  [accordion {:on-value-change handle-value-change}])
```

Left alone:

```clojure
;; a component's own callback prop, passed on
(defn dialog [{:keys [on-close]}]
  [button {:on-click on-close}
   "Close"])

;; a binding not passed as an :on-* prop value
(let [on-value-change (fn [value]
                        (save! value))]
  (on-value-change 1))
```

### Why

A reader sees `on-value-change` and looks for where it came in as a prop. A `handle-` name says at once that the
function is defined here. The fix examples of `inline-handler-logic` already use `handle-<thing>-<event>`.

### Fix

Report a `let`-like binding named `on-<event>` whose value is a `fn`, `#(…)` or `partial` call, and which is passed as
the value of an `:on-*` prop. The hint gives the `handle-<event>` name.

### Decisions

Settle these before starting:

- **`defn` handlers:** count a `defn` or `defn-` named `on-<event>` that is passed to an `:on-*` prop, or only `let`
  bindings. Proposed: `let` bindings first; a top-level `defn` name is more often a deliberate API.
- **Different event:** a binding `on-select` passed to `:on-click`. Proposed: flag it the same way; the hint names the
  prop's event (`handle-click`).
- **Destructured props:** a name bound by destructuring the component's own props is never flagged, even when it is
  rebound or wrapped.

<!-- SECTION:DESCRIPTION:END -->
