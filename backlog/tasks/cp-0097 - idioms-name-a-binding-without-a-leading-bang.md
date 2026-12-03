---
id: CP-0097
title: "idioms: name a binding without a leading `!`"
status: Done
labels: ["idioms", "clj", "cljs"]
created_date: "2026-12-01"
updated_date: "2026-12-01"
references: []
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

Code names an atom or a ref with a leading `!`:

```clojure
;; flagged
(let [!open (r/atom false)
      !input (use-ref nil)]
  [:input {:ref !input
           :on-focus #(reset! !open true)}])

;; fix
(let [open (r/atom false)
      input-ref (use-ref nil)]
  [:input {:ref input-ref
           :on-focus #(reset! open true)}])
```

### Why

In Clojure, `!` marks a function with side effects, at the end of its name: `reset!`, `swap!`, `save-draft!`. A leading
`!` on a value borrows that sign for a different meaning. A reader sees `!open` and cannot tell at once whether it is a
value or a call. The deref already shows the reader that a name holds a reference: `@open`, `(.-current input-ref)`.

### Fix

Report a binding whose name starts with `!` in `let`, `letfn`, `loop`, `binding`, `with-let`, function parameters,
destructuring and `def`.

Leave alone:

- a name that ends with `!`, such as `save-draft!`;
- `!` alone or inside a name, such as `not!=`;
- a name the code does not bind, such as a keyword `:!open`.

The hint gives the name without the `!`. When that name is already bound in the same scope, the hint says to pick
another name, such as `open-ref`.

### Notes

Some Clojure code uses the `!` prefix on purpose for atoms. Off by default, or a cleanup tier, so a project that uses
the prefix as its convention is not blocked. Decide the group: `idioms` holds for both platforms; atoms and refs are
common in Reagent code, but the name rule does not depend on Reagent.

<!-- SECTION:DESCRIPTION:END -->
