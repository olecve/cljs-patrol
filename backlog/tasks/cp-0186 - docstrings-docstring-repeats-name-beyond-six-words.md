---
id: CP-0186
title: "docstrings: report a longer docstring that only repeats the name"
status: Idea
assignee: []
created_date: "2026-12-24T16:00:00Z"
labels:
  - docstrings
priority: medium
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

`docstring-repeats-name` reports a docstring of at most six words whose content words are all in the name. A longer
docstring padded with small words escapes:

```clojure
;; reported today
(def user-data
  "The data of a user."
  {})

;; missed: eight words, but only "height", "header" and "step" carry meaning
(def step-header-height
  "The height of the header of a step."
  "45px")
```

ESLint's `jsdoc/informative-docs` has no word cap. It requires "at least one word not already in the code", after it
drops a list of useless words (default `a`, `an`, `i`, `in`, `of`, `s`, `the`) and applies aliases. It counts the name,
the enclosing class name and the parameter names as the code.

### Proposed

An experimental rule (see CP-0185) in the `docstrings` group, or an experimental option of `docstring-repeats-name`:

1. A one-line docstring of up to 12 words is reported when every word left after dropping the filler list is in the var
   name, with plurals folded. Keep today's guards: nonempty content, and no operator or backticked code in the text.
2. Config for the filler list and for aliases, as in `informative-docs`.

### Open questions

- Raise the cap to 12, or drop it as `informative-docs` does? Proposed: 12 first, then decide from findings.
- Count parameter names as name words, as `informative-docs` does? It would catch `"The id of the user."` on
  `(defn user-id [user] ...)`, but check its findings first.

<!-- SECTION:DESCRIPTION:END -->

## Definition of Done

<!-- DOD:BEGIN -->

- [ ] The missed example above is reported when the rule is on, and nothing new is reported when it is off.
- [ ] A docstring with one content word outside the name, such as a unit or a condition, is left alone.
- [ ] Rule docs show reported and left-alone examples and the config.

<!-- DOD:END -->
