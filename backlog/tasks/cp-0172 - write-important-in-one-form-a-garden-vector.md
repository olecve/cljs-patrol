---
id: CP-0172
title: "Write !important in one form: a Garden vector"
status: Idea
assignee: []
created_date: "2026-12-22T15:00:00Z"
labels:
  - spade
  - style-values
priority: low
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

A project can write `!important` in three forms. Each form is read differently by `unlisted-style-value`:

```clojure
(ns app.css)

(defn important [value]
  (str (if (keyword? value) (name value) value) " !important"))
```

```clojure
;; 1. A string: read as the value before `!important`.
(defclass card []
  {:box-shadow "0 2px 4px red !important"})       ; reported

;; 2. A call of a helper: not read at all.
(defclass card []
  {:box-shadow (important "0 2px 4px red")})      ; not reported

;; 3. A Garden vector: read as its elements.
(defclass card []
  {:box-shadow [["0 2px 4px red" "!important"]]})  ; reported
```

Garden has no helper for `!important`. The vector form works because Garden joins an inner vector with spaces.

The vector form is the only one that keeps a token as a token: `[[app.tokens/shadow-m "!important"]]` passes when the
token is listed, and `[[app.tokens/shadow-m :!important]]` too. A string cannot hold a token, and a `str` call joins the
token to text. A helper call hides its argument from every rule.

### Proposed

A rule that reports the other two forms, with the hint "Write `!important` as a Garden vector:
`[[value \"!important\"]]`.":

- A string value that ends in `!important`, such as `"none !important"`.
- A call of a configured helper, such as `:important-fns #{app.css/important}`, in a style value.
- A `str` call whose last argument is a string that ends in `!important`.

A project can then remove its helper and has one form to read and to check.

### Open questions

- Which group the rule belongs to: `spade`, since it is about how a Spade style is written, or `style-values`.
- Whether the rule reads every property, or only the properties of a style-values entry.
- Whether `:!important` and `"!important"` are both accepted as the last element, or only one of them.

<!-- SECTION:DESCRIPTION:END -->

## Definition of Done

<!-- DOD:BEGIN -->

- [ ] Tests cover each reported form, the vector form with a string and with a keyword, and a helper that is not
      configured.
- [ ] Rule docs updated with an example of each form.

<!-- DOD:END -->
