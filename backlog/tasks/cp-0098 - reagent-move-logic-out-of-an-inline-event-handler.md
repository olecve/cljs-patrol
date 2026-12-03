---
id: CP-0098
title: "reagent: move logic out of an inline event handler"
status: Done
labels: ["reagent", "cljs"]
created_date: "2026-12-01"
updated_date: "2026-12-01"
references: []
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

An `:on-*` prop holds a handler with its own logic, written inline in the Hiccup:

```clojure
;; flagged
[button {:on-click #(remember-focus (let [visible (set item-ids)]
                                      (fn [new-ids] (count (take-while visible new-ids))))
                                    on-show-all)}
 "Show all"]

;; fix
(let [handle-show-all-click (fn []
                              (let [visible (set item-ids)
                                    place-after (fn [new-ids]
                                                  (count (take-while visible new-ids)))]
                                (remember-focus place-after on-show-all)))]
  [button {:on-click handle-show-all-click}
   "Show all"])
```

Left alone, a handler that only passes values on:

```clojure
[button {:on-click #(on-select id)} "Select"]
[button {:on-click (fn [_] (rf/dispatch [::select id]))} "Select"]
```

### Why

Hiccup is for the shape of the view. A handler with a `let`, a nested `fn` or a chain of calls mixes behavior into that
shape, and the reader must decode it inside a props map. A named handler says what the event does, can be read on its
own, and keeps the props map short.

### Fix

Report an `:on-*` value that is a `#(…)` or an `fn` when its body has one of these:

- a `let`, `when-let`, `if-let` or another binding form;
- a nested `fn` or `#(…)`;
- more than one call at its top level, or calls nested more than two deep.

The hint says to move the body to a named handler, `handle-<thing>-<event>`, in the component's `let` or as a `defn-`.

Leave alone a body that is one call with plain arguments: a symbol, a keyword, a literal, or a vector of them.

### Notes

Calibrate on open-source Reagent code before choosing the thresholds; "more than one call" and "two deep" are first
guesses. Check `.preventDefault` and `.stopPropagation`: `(fn [e] (.preventDefault e) (submit))` may need its own
allowance. Platforms `#{:cljs}`, with the `reagent` group.

<!-- SECTION:DESCRIPTION:END -->
