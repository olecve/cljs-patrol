---
id: CP-0113
title: "Clojure support: resolve local bindings before imports with one scope model"
status: Done
labels: ["core", "clj", "cljs"]
milestone: m-1
created_date: "2026-12-04"
updated_date: "2026-12-07"
references:
  - https://github.com/olecve/cljs-patrol/pull/204
  - https://github.com/olecve/cljs-patrol/pull/208
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

Head resolution reads imports exactly since CP-0094, but a local binding that reuses an imported or core name is handled
as before: some lookups check locals after imports, and none knows the platform of a binding written in a reader
conditional. A name a local rebinds can then resolve to the import, and a rewrite hint can change behavior.

```clojure
;; ratom is a local here, not the renamed Reagent atom
(ns app.views
  (:require
   [reagent.core :refer [atom] :rename {atom ratom}]))

(defn editor []
  (let [ratom cljs.core/atom
        draft (ratom "")]
    [:input {:value @draft}]))
```

### Why

A wrong head resolution either loses a finding or suggests a rewrite that calls a different function than the code does.

### Fix

One shared scope model that every head lookup uses before imports:

- a `let`-like binding is in scope in later initializers and the body, not in its own initializer;
- parameters are in scope in their body, `letfn` names in all its functions, `as->` names in their thread step;
- a binding written in a reader conditional or splice binds only on that branch's platform;
- method forms are found through reader-conditional wrappers.

### Acceptance

Each case below must give main's result before CP-0094 or the documented correction. They come from review rounds of the
first attempt in PR 204, which patched them one at a time and kept opening new cases.

```clojure
;; a binding does not shadow an import in its own initializer
(ns app
  (:require
   [reagent.core :refer [atom]]
   [re-frame.core :as rf]))

(let [atom (atom "")]
  [:input {:value @atom
           :on-change #(rf/dispatch [::text %])}])

;; a ClojureScript-only binding does not hide a Clojure assertion (app.cljc)
(ns app
  #?(:clj (:require [clojure.test :refer [is]])))

(let [#?@(:cljs [is identity])]
  #?(:clj (is true "m")))

;; method parameters behind a reader conditional shadow core names (app.cljc)
(defprotocol P
  (run [this not]))

(reify P
  #?(:clj (run [this not]
            (not (= 1 2)))
     :cljs (run [this not]
             (not (= 1 2)))))

;; an as-> name inside cond-> shadows core map
(defn run [transform ready? f xs]
  (cond-> transform
    ready? (as-> map
                 (vec (map f xs)))))
```

Also: the renamed-import example above keeps its `controlled-input-dispatch` finding.

### Done

Step 1 of three, merged in PR 208. `heads/binding-scopes` returns the forms around a location that bind a bare name,
with the platforms each applies to, and `resolve-head` asks it before any import in every arity. With candidates,
bindings are read only when the head could resolve to a candidate. Every case under Acceptance and Notes is a test.

The model follows one policy: when a scope is uncertain, the name is a local, which can only lose a finding; a bound
name never resolves to an import, which would give a wrong rewrite. Review rounds kept finding corners of the same
kinds, so they are closed by broad rules instead of one case at a time:

- a binding pattern or parameter vector is in its own names' regions, so defaults see earlier names;
- `#(...)` counts as a list in every context check;
- either of `as->`'s first two symbols is its name;
- a binding under an unknown reader feature (`:bb`, `:default-only`, a custom one) binds on every platform;
- a form with more than 3 unknown reader conditionals in its binding slots, or more than 8 alternative views, binds
  every name written in it over the whole form, so the work stays linear.

`locally-bound?` and `bound-below?` keep their behavior on the same data. Switching the groups that call them is
CP-0122. Definitions in quoted or `comment` code are CP-0123.

### Notes

The last commit of PR 204 (`b72d4f1`, explicit `clojure.core` imports) was mutation-tested with mutacio-clj v0.1.5 over
`cljs-patrol.parser`, `cljs-patrol.heads` and `cljs-patrol.groups.idioms` (`-s b72d4f1^`): 50 mutants, 44 killed, 6
survived, all in `idioms`. Four are equivalent: `first` to `last` and `every?` to `some` after an `(apply = ...)` guard
(`describe-head` and `settle-head`; in `settle-head` the `if-let` over `(seq (keep ...))` also rules out the empty case
where `every?` and `some` differ). Two are a real gap, which this task covers: in `describe-head`, the shared head of
mixed descriptions can be the `:core` one instead of the `:local` one (`filter` to `remove`, `=` to `not=`), and no test
fails. Callers check a local binding only when the head's kind is `:local`, so add this acceptance case:

```clojure
(ns app.core
  (:require
   #?(:clj [clojure.core :refer [map]])))

(defn labels [xs]
  (let [map (fn [f coll] (mapv f coll))]
    (vec (map str xs))))
```

The `let` shadows `map` on both platforms, so `vec-of-map-filter` must not report `(vec (map str xs))`. Main reports
nothing today; with the `filter` to `remove` mutant applied it reports the form, so this case kills both survivors.

An explicit core refer must not win over a local either. `resolve-head` accepts an explicit refer before it checks local
bindings, so today `conditional-assertion` leaves this `if` alone, although `=` here is the local project function:

```clojure
(ns app.core-test
  (:require
   [cljs.core :refer [=]]
   [cljs.test :refer [is]]
   [app.checks :as checks]))

(let [= checks/=]
  (is (= :mode (if flag expected-a expected-b))))
```

The `if` must be reported, as it is without the refer.

Switching each lookup is CP-0122.

<!-- SECTION:DESCRIPTION:END -->
