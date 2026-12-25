---
id: CP-0189
title: "docstrings: count a hyphenated word as one word in docstring-repeats-name"
status: Idea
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

### Open questions

- The rule is on by default, so projects with a baseline may get new findings. Measure how many on real code before
  release, and name the change in the changelog.

<!-- SECTION:DESCRIPTION:END -->

## Definition of Done

<!-- DOD:BEGIN -->

- [ ] The missed example above is reported.
- [ ] A docstring of seven words to a reader is still left alone.
- [ ] The rule docs say how words are counted.

<!-- DOD:END -->
