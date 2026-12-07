---
id: CP-0113
title: "Clojure support: resolve local bindings and non-executing definitions before imports"
status: Idea
labels: ["core", "clj", "cljs"]
milestone: m-1
created_date: "2026-12-04"
updated_date: "2026-12-04"
references:
  - https://github.com/olecve/cljs-patrol/pull/204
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

### Definitions in code that does not run

A definition inside quoted code or core's `(comment …)` never runs, so it should not shadow a core name; a definition
inside an evaluated unquote does run. CP-0094 left this as on main. Cases to get right, from the same review rounds:

```clojure
;; core's comment: cond stays core's
(comment
  (def cond (fn [& xs] (count xs))))

;; an evaluated unquote runs: cond is shadowed
`[~(def cond (fn [& xs] (count xs)))]

;; a project function named comment runs its argument: cond is shadowed
(ns app
  (:refer-clojure :exclude [comment]))

(defn comment [x]
  x)

(comment
  (def cond (fn [& xs] (count xs))))

;; a qualified comment from another namespace runs its argument too
(ns app
  (:require
   [my.core :as m]))

(m/comment
  (def cond (fn [& xs] (count xs))))

;; a require inside an evaluated unquote changes the namespace
`~(require '[other :refer [cond]])
```

Walk nested syntax-quotes and unquotes once each: a first attempt visited each nested unquote again for every enclosing
syntax-quote, and time grew exponentially with the nesting depth.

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

Settle the scope model first and test it on its own, then switch each lookup (heads, idioms, tests,
react-testing-library-cljs, hiccup, reagent, a11y) to it. Compare every group with main on the test projects and on real
projects, and time it on a large project.

<!-- SECTION:DESCRIPTION:END -->
