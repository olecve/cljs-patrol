---
id: CP-0188
title: "comments: report a bare See pointer above a call to the same var"
status: Done
assignee: []
created_date: "2026-12-24T16:00:00Z"
labels:
  - comments
priority: low
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

A comment that only points to a var, directly above a call to that var, tells the reader nothing the call does not.

```clojure
;; reported
(defn can-edit? [user doc]
  ;; See `permissions/editor?`.
  (permissions/editor? user doc))

;; left alone: the pointer leads somewhere the code does not
;; See `permissions/editor?` for who counts as an editor.
(def edit-roles #{:owner :editor})
```

No common linter compares a line comment with the code next to it. Broader checks, such as comment words that all appear
in the next lines, a trailing "see" pointer, or frames like "How long", flag useful comments too often. This narrow
shape is the safe one, but there is little evidence yet of how often it occurs.

### Proposed

An opt-in rule (see CP-0185) in the `comments` group: report an own-line comment block whose whole text is
`See <symbol>`, with optional backticks and a final period, when that symbol is the head of a call within the next eight
lines of the same enclosing form.

### Decisions

- Ship the rule opt-in. Findings from projects that enable it will inform any change to the default.
- Compare the symbol exactly as written, including its alias.

### Fix

The comments group reads the whole own-line block as a pointer and looks for a matching call head. The search looks only
at the form right below the block and ends eight lines after the block. A blank line or another comment before that
form, a reader conditional as that form, or a pointer that continues a trailing comment in its column leaves the pointer
alone. The finding points to the start of the comment and uses its normalized text and the call head for the baseline.
Delete the comment when the call already gives the same information.

<!-- SECTION:DESCRIPTION:END -->

## Definition of Done

<!-- DOD:BEGIN -->

- [x] The reported example gives one finding when the rule is on.
- [x] A pointer with more words, or to a var not called below it, is left alone.
- [x] Rule docs explain why broader comment checks were not taken.

<!-- DOD:END -->
