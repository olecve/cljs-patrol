---
id: CP-0135
title: "idioms: bang-prefixed-binding suggests no name the body binds again"
status: Idea
priority: medium
labels: ["idioms", "clj", "cljs"]
created_date: "2026-12-08"
updated_date: ""
references: []
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

The hint checks the suggested name only against the same binding form and the forms around it. A name bound again inside
the binding's own scope is missed, so following the hint changes what an inner use refers to:

```clojure
;; hint today: "Name it `step`." — but the body binds step again
(defn advance [{:keys [!step]} change]
  (let [step (merge @!step change)]
    (reset! !step step)))

;; renamed as hinted, the reset! now writes into the merged map, not the atom
(defn advance [{:keys [step]} change]
  (let [step (merge @step change)]
    (reset! step step)))
```

### Fix

Treat a name as taken when any binding form inside the binding's scope, where the `!` name is used, binds it too
(`heads/binding-scopes` and the scope regions give this). Then the hint falls back to "pick another name." or, for a
ref, to the `-ref` name when that one is free.

### Tests

- The example above: no plain-name suggestion.
- A body that binds the name only where the `!` name is no longer used: the plain name is still suggested.
- A ref whose plain name the body binds again: `-ref` suggested.

<!-- SECTION:DESCRIPTION:END -->
