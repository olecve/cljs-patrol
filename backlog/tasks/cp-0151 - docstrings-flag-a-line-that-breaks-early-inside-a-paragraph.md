---
id: CP-0151
title: "docstrings: flag a line that breaks early inside a paragraph"
status: Idea
assignee: []
created_date: "2026-12-16T10:00:00Z"
labels:
  - docstrings
dependencies: []
priority: low
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

An edit to a docstring can leave a short line in the middle of a paragraph. The text is correct, but it looks badly
formatted. Code formatters do not change the inside of a string, and no rule of the `docstrings` group looks at line
breaks:

```clojure
(defn basket-total
  "Adds up the basket.

  Items without a price are skipped, and a discount
  applies to
  the items that remain, in the order they were added."
  [items]
  (reduce + (keep :price items)))
```

### Decide first

A rule may not be the right tool. The problem is cosmetic, and the fix is mechanical: the "fill paragraph" command of an
editor does it. Build the rule only when a project asks for it.

### Fix

If it is built, keep the rule narrow and `:off` by default:

- Read the docstring one paragraph at a time. A blank line ends a paragraph.
- Flag a line when the first word of the next line fits on it with 30 or more characters to spare. Measure against the
  longest line of the same paragraph, so the rule needs no configured line width.
- Leave a line alone when it ends a sentence or ends in a colon.
- Leave the whole paragraph alone when it holds a list, a table, a code sample, a URL, or lines with different
  indentation.
- The hint says to wrap the whole paragraph again.

Known miss: a paragraph whose lines are all equally narrow, next to a wide one. Only a configured line width finds it,
and that also reports paragraphs that are narrow on purpose.

### Tests

A short line in the middle of a paragraph, a short last line, a line that ends a sentence, a list, a code sample, a URL,
a paragraph that is narrow throughout, and a first line that starts after the opening quote.

<!-- SECTION:DESCRIPTION:END -->

## Definition of Done

<!-- DOD:BEGIN -->

- [ ] #1 After merge, delete the branch locally and on GitHub, and remove its worktree when the work used one

<!-- DOD:END -->
