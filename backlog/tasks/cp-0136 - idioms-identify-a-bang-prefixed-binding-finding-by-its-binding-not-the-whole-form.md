---
id: CP-0136
title: "idioms: identify a bang-prefixed-binding finding by its binding, not the whole form"
status: Idea
priority: high
labels: ["idioms", "core", "clj", "cljs"]
created_date: "2026-12-08"
updated_date: ""
references: []
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

A baseline entry for `bang-prefixed-binding` stores the whole binding form as `:form`: the `let`, `loop` or `defn` with
its body. Any edit inside that form, even one unrelated to the binding, changes the identity, so the finding looks new
and `--baseline` fails:

```clojure
;; baseline entry, :form is the whole let
(let [!open (atom false)]
  [panel {:open? @!open
          :on-toggle #(swap! !open not)}])

;; one unrelated edit in the body: the same finding now counts as new
(let [!open (atom false)]
  [panel {:open? @!open
          :title "Settings"
          :on-toggle #(swap! !open not)}])
```

Renaming another local that the body mentions has the same effect.

### Fix

Identify the finding by the binding at fault instead of the form around it:

- a `let`-like binding: the binding pair, such as `!open (atom false)`;
- a parameter or a destructuring entry: the entry itself, such as `!source` in `{:keys [!source]}`;
- plus the rule, the file and the enclosing top-level name (already stored as `:test`), and the binding name as `:kind`.

Edits in the body or to other bindings then leave the identity alone. Two bindings with the same name in one top-level
form stay apart through their initializers.

### Migration

A baseline written by an earlier version holds the whole form. When reading it, match such an entry to a current finding
by rule, file, top-level name and binding name, so an upgrade needs no `--allow-new` rebuild. The next
`--baseline-write` stores the new, shorter form.

### Tests

- The example above: the edited form still matches its baseline entry.
- Renaming another local in the same body: still matches.
- Two `!open` bindings in one function, with different initializers: two identities.
- An entry written by the earlier version matches after the upgrade, and is rewritten short on the next write.

<!-- SECTION:DESCRIPTION:END -->
