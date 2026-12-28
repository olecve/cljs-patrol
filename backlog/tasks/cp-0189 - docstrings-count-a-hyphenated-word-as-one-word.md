---
id: CP-0189
title: "docstrings: count a hyphenated word as one word in docstring-repeats-name"
status: Done
assignee: []
created_date: "2026-12-25T12:00:00Z"
labels:
  - docstrings
priority: low
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

`docstring-repeats-name` reads a docstring of at most six words. It splits words on anything but letters and digits, so
a hyphenated word counts as two or three, and a docstring that is six words to a reader escapes:

```clojure
;; missed: "sub-steps" counts as two words, so the docstring counts as seven
(def checkout-flow-sub-steps
  "The sub-steps of the checkout flow."
  [])
```

### Proposed

Count a hyphenated word as one word for the six-word limit. Keep splitting it into parts for the match against the name,
so `sub-steps` still matches `sub` and `steps` in the name.

### Decisions

- Use the new count by default as part of the existing rule.
- Before release, measure the new findings on real code and note the change in the changelog.

### Fix

The six-word limit counts letters and digits joined by single hyphens as one word. En and em dashes separate words.
Filler removal and name matching still use the individual parts. The rule now reports the six-word checkout example and
leaves its seven-word variant alone.

Before the release, the change was run on real code: each new finding was a docstring that repeats its name.

<!-- SECTION:DESCRIPTION:END -->

## Definition of Done

<!-- DOD:BEGIN -->

- [x] The missed example above is reported.
- [x] A docstring of seven words to a reader is still left alone.
- [x] The rule docs say how words are counted.

<!-- DOD:END -->
