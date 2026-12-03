---
id: CP-0096
title: "idioms: require or import a namespace or class instead of writing its full name"
status: Idea
labels: ["idioms", "clj", "cljs"]
milestone: m-1
created_date: "2026-11-28"
updated_date: "2026-11-28"
references: []
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

Code calls a var or a Java class by its full name inside a function body, instead of requiring the namespace with an
alias or importing the class:

```clojure
;; flagged
(clojure.java.io/file "/tmp/app.clj")
(java.io.File/createTempFile "app" ".clj")
(defn size [^java.io.File f] (.length f))

;; fix
(ns my.app.files
  (:require [clojure.java.io :as io])
  (:import (java.io File)))

(io/file "/tmp/app.clj")
(File/createTempFile "app" ".clj")
(defn size [^File f] (.length f))
```

### Why

The ns form is where a reader looks for what a namespace depends on. A full name in a body hides a dependency there, is
longer to read, and repeats the namespace at every call. An alias or an import says it once.

### Fix

Report a written full name in code when an alias or an import would do:

- a var by its full namespace name, such as `clojure.java.io/file` or `clojure.string/join`;
- a Java class by its package name: a constructor (`java.io.File.`), a static call (`java.io.File/separator`), a type
  hint (`^java.io.File`) and a `catch` or `instance?` class.

Leave alone:

- syntax quote, where a macro must emit full names: `` `(clojure.java.io/file ~path) ``;
- `clojure.core/…` and `cljs.core/…`, written to step past a local or a var of the same name;
- the ns form itself, `(comment …)`, `#_` forms and quoted data;
- classes in `java.lang`, which Clojure imports already, and JavaScript names (`js/…`, `goog.…`) in ClojureScript.

The hint names the fix: the `:require` alias or the `:import` to add, and the shorter name to write. When the namespace
already has an alias or an import for that namespace or class, the hint says to use it.

### Notes

Platforms `#{:clj :cljs}`: it holds for both, but Java classes matter in `.clj` and `.cljc` `:clj` branches (CP-0078,
CP-0088). Decide whether one full name used once should be reported, or only when the same name appears more than once;
check what clj-kondo already reports first, so the rule does not repeat it.

<!-- SECTION:DESCRIPTION:END -->
