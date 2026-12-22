---
id: CP-0172
title: "style-values: check a value wrapped in an important helper"
status: Idea
assignee: []
created_date: "2026-12-22T15:00:00Z"
labels:
  - style-values
priority: low
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

A project can have a helper that appends `!important` to a style value:

```clojure
(ns app.css)

(defn important [value]
  (str (if (keyword? value) (name value) value) " !important"))
```

`unlisted-style-value` reads a string with `!important` at the end as the value before it, so
`"0 2px 4px red !important"` is reported. A call of the helper is not read at all, so the same value written through it
is not reported:

```clojure
(defclass card []
  {:box-shadow (important "0 2px 4px red")})  ; not reported

(defclass card []
  {:box-shadow "0 2px 4px red !important"})   ; reported
```

The rule then also cannot allow a listed token in the helper, such as `(important app.tokens/shadow-none)`: the call is
left alone, but not because the value is on the list.

### Options

1. An entry or group option that names the helpers, such as `:important-fns #{app.css/important}`. A call of one of them
   is read as its argument, as a string with `!important` is read today.
2. No option: a project writes `"none !important"` or `(str value " !important")`, which the rule already reads. The
   helper then has no use in style values.
3. Report a call of a configured helper as its own finding, so that a project can remove the helper.

### Open questions

- Whether a helper for `!important` is worth keeping in a project at all, since a string with `!important` already works
  in Garden and in the rule.
- Whether the other rules that read style values, such as the focus-ring rules, need the same reading.

<!-- SECTION:DESCRIPTION:END -->

## Definition of Done

<!-- DOD:BEGIN -->

- [ ] An option is chosen and recorded in the rule docs.
- [ ] Tests cover a listed value and an unlisted value in the helper, and a keyword argument.

<!-- DOD:END -->
