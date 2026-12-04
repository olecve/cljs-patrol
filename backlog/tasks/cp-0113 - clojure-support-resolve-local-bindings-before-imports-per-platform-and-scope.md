---
id: CP-0113
title: "Clojure support: resolve local bindings before imports, per platform and scope"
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

### Notes

Settle the scope model first and test it on its own, then switch each lookup (heads, idioms, tests,
react-testing-library-cljs, hiccup, reagent, a11y) to it. Compare every group with main on the test projects and on real
projects, and time it on a large project.

<!-- SECTION:DESCRIPTION:END -->
