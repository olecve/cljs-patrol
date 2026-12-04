---
id: CP-0094
title: "Clojure support: read namespace imports exactly in the shared reader"
status: Done
labels: ["core", "clj"]
milestone: m-1
created_date: "2026-11-28"
updated_date: "2026-12-03"
references:
  - https://github.com/olecve/cljs-patrol/pull/197
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

The shared namespace reader (`find-ns-info` in `parser.clj`) and the head resolver (`heads.clj`) read only part of an
`ns` form. They do not read `:use`, `:use-macros`, `:refer :all`, or libspecs behind a reader conditional in the written
source. Rules then guess: the tests rules check a form unless the file clearly makes the name something else (CP-0090).

### Why

Clojure code uses `:use`, `:refer :all` and `.cljc` requires behind `#?` more than ClojureScript code. Exact imports let
every group resolve heads the way the compiler does.

### Fix

Read every import form, in one place, and keep the result exact for each platform:

- `:use` with `:only`, `:exclude` and `:rename`; `:use-macros` with `:only`; `:refer :all` with `:exclude`; `:rename` on
  `:require`; `:as-alias`.
- A libspec behind `#?` or `#?@`, nested ones included, per branch. Keep what each branch imports apart: the same alias
  or refer can name a different namespace on each platform.
- A regular alias and a macro alias of the same name, as ClojureScript allows: a macro call resolves through the macro
  alias.
- Options read in pairs, so a trailing flag such as `:reload` is ignored, and a prefix list such as
  `(clojure [string :as str])` is read or skipped without losing the other libspecs.
- Definitions inside `#_`, quoted forms and `(comment ...)` do not shadow anything.

### Notes

A first try in PR 197 changed the shared reader for every group. Two review rounds found eight cases where findings that
main reports were lost. Use them as the acceptance tests, each with main's result:

1. `#_(defn is [x] x)` beside `(:require [clojure.test :refer [is]])` must not hide `is` findings.
2. `#_(defn atom ...)` must not stop a referred Reagent `atom` from counting as local state
   (`controlled-input-dispatch`).
3. `[#?(:clj clojure.test :cljs cljs.test) :as t]` keeps the alias `t`.
4. `#?(:clj [clojure.test :as t] :cljs [my.test :as t])`: `t/deftest` in the `:clj` branch is a test.
5. `(:use-macros [cljs.test :only [deftest is testing]])` imports the three macros.
6. `(:use [reagent.core :only [atom] :rename {atom ratom}])` imports `ratom`, not `atom`.
7. `#?(:clj [clojure.test :refer [deftest is]] :cljs [my.test :refer [deftest is]])`: refers per branch.
8. `[my.test :as t]` with `(:require-macros [cljs.test :as t])`: `t/deftest` is the `cljs.test` macro.
9. `#?@(:clj #?(:bb [] :default [[clojure.test :as ct]]))` keeps the alias `ct`.

Run every group's tests and compare the findings with main on the test projects before changing the reader for all
groups. When the reader is exact, the tests rules can drop their fail-open guess from CP-0090.

### Order

After CP-0088 and CP-0090. Builds on the platform views of CP-0088 for the per-branch part.

<!-- SECTION:DESCRIPTION:END -->
