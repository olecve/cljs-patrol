---
id: CP-0088
title: "Read each .cljc branch for its own platform"
status: Done
labels: ["core", "clj"]
priority: high
milestone: m-1
created_date: "2026-11-28"
updated_date: "2026-11-28"
references:
  - https://github.com/olecve/cljs-patrol/pull/196
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

The shared walker reads every branch of a reader conditional. In a `.cljc` file, a ClojureScript rule also reads the
`:clj` branch, and some helpers read only the `:cljs` branch. This already gives wrong findings, with or without
`--experimental-clj`:

```clojure
#?(:clj  [:img]
   :cljs [:img])
;; two img-alt-missing findings, where ClojureScript renders one :img

#?(:clj  (reg-sub :same (fn [_] 1))
   :cljs (reg-sub :same (fn [_] 2)))
;; duplicate-subs, though only one of them exists on each platform
```

A `require` behind `#?` does not give its alias to the generic namespace reader, while `cljs-ns-info` reads it.

### Why

`.cljc` files hold shared code. Duplicate and false findings there make users doubt every finding.

### Fix

Parse a `.cljc` file once, then give each platform its own view: the active forms, nested `#?` and `#?@` splices, the
namespace aliases and refers, and the declarations and usages that cross-file rules use. A rule reads the view of each
platform it applies to (CP-0078). Rules about the written source, such as layout and comments, keep reading the file
once.

### Notes

Filtering callbacks or finished findings is not enough: some handlers search the whole file, and an inactive declaration
can already change a conclusion. Do not take `cljs.core` in a head as proof of ClojureScript: the head resolver maps
`clojure.core` to `cljs.core` on purpose.

### Order

After CP-0078. A shown finding that holds in both branches is CP-0091.

<!-- SECTION:DESCRIPTION:END -->
