---
id: CP-0121
title: "re-frame: flag an effects map that mixes :fx with other effect keys"
status: Idea
priority: medium
labels: ["re-frame", "cljs"]
created_date: "2026-12-07"
updated_date: "2026-12-07"
references: []
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

A `reg-event-fx` handler can return `:fx` next to other effect keys. The effects then run in two places: the keys in map
order, and `:fx` in vector order. A reader cannot see the order from the code, and new effects get added to whichever
place is closer.

```clojure
;; flagged
(reg-event-fx
 ::checkout-failed
 (fn [{:keys [db]} [_ order-id]]
   {:db (assoc db :checking-out? false)
    :fx [[:dispatch [::reload-cart order-id]]]
    ::notice/show "Checkout failed."}))

;; fix
(reg-event-fx
 ::checkout-failed
 (fn [{:keys [db]} [_ order-id]]
   {:db (assoc db :checking-out? false)
    :fx [[::notice/show "Checkout failed."]
         [:dispatch [::reload-cart order-id]]]}))
```

Left alone:

```clojure
;; :db next to :fx is the usual shape
{:db db
 :fx [[:dispatch [::reload-cart]]]}

;; no :fx at all
{:db db
 :dispatch [::reload-cart]}
```

### Why

re-frame documents `:fx` as the place for every effect except `:db`. One vector keeps the order explicit and the effects
in one place.

### Fix

A new rule `reg-event-fx-mixed-fx` in the `re-frame` group, cleanup tier. In each `reg-event-fx` handler, report a
returned map literal that has `:fx` and any key other than `:db`. Name the extra keys in the message, and suggest moving
each into the `:fx` vector as `[key value]`.

How it fits the group today:

- `classify-event-fx-return` (behind `reg-event-fx-db-only` and `reg-event-fx-empty`) reads only the last form of the
  handler fn's body, and only when that form is itself a map literal. Its `fn-body-last` also needs a parameter vector
  right after `fn`, so a multi-arity handler is skipped.
- `deprecated-effects` is not handler based: it reports any `:dispatch-n` keyword token in the file.
- `hiccup/result-locs` (with `ns-info`) already returns every position whose value becomes the value of a form, through
  `let`, `if`, `when`, `cond`, `case`, `do` and Reagent's `with-let`, with heads resolved. Use it on the handler body's
  last form to find the returned maps, instead of a new walker. Keep the existing two rules as they are; moving them
  onto the same walk is a separate change.

### Decisions

- **Strict mode: not in this task.** Reporting every effect key outside `:fx` would flag most handlers that use
  `:dispatch` or a custom effect, and it overlaps `deprecated-effects`. If wanted later, file it as its own opt-in rule
  (for example `:re-frame {:fx-only true}`), so a project can take the mixed-map rule alone.
- **Map literals only: yes.** Check map literals in return positions of the handler fn. Left alone: a map returned from
  another fn, a map named by a local (`(let [effects {…}] effects)`), and a map built with `assoc`, `merge` or `cond->`.
  Following a `let`-bound local is a possible follow-up; the props reader in the `a11y` group does the same for Hiccup
  props.
- **Handler shapes:** a `fn` or `fn*` literal as the last argument of `reg-event-fx`, interceptors before it allowed,
  every arity. A handler named by a symbol is left alone.
- **Keys:** any key other than `:db` and `:fx` counts, namespaced keys included (`::notice/show`). A computed key is
  left alone.

### Tests

- The flagged example, and the same map under `let`, `if` (both branches), `cond` and `when`.
- `{:db … :fx …}`, `{:fx …}` alone and a map with no `:fx`: no finding.
- A multi-arity handler, a handler with interceptors, and a handler named by a symbol (no finding).
- A map built with `assoc` or `merge`, and a map named by a local: no finding.

### Estimate

Small: one PR with the rule, docs and tests, reusing `result-locs`; one or two review rounds.

<!-- SECTION:DESCRIPTION:END -->
