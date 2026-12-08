---
id: CP-0130
title: "config: turn off a single rule, and read a library's public styles as used"
status: Idea
priority: medium
labels: ["core", "spade", "cljs"]
created_date: "2026-12-08"
updated_date: ""
references: []
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

`--only` and `--disable` work on whole groups. A project that wants most of a group but not one of its rules has to
leave the whole group out.

The common case is a component library checked on its own. Its styles are called from the applications that use it,
which its run does not read, so `unused-styles` reports every public style:

```clojure
;; in the library: no caller here, but applications call it
(ns ui-kit.button.styles
  (:require
   [spade.core :refer [defclass]]))

(defclass primary-button []
  {:padding "8px 16px"})
```

The project then leaves out the `spade` group, and loses `defattrs-as-data` and the selector rules with it.

### Fix

Two parts, either useful alone:

1. A config key that turns off named rules, such as `{:disabled-rules #{:unused-styles}}`, applied after `--only` and
   `--disable`, with an error for an unknown rule id.
2. A `spade` option that counts a public style as used, such as `{:spade {:public-styles-used? true}}`, so a library
   still gets `unused-styles` for its private styles.

<!-- SECTION:DESCRIPTION:END -->
