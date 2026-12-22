---
id: CP-0171
title: "comments: report a comment that repeats the name of the next function"
status: Idea
assignee: []
created_date: "2026-12-22T14:00:00Z"
labels:
  - comments
priority: low
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

A one-line comment right above a function often says only what the name already says:

```clojure
;; Settings drawer
(defn- settings-drawer [props]
  ...)

;; Main component
(defn order-panel [props]
  ...)
```

`restating-comment` does not read these comments. It leaves alone every line that comes before `(def…`, `[` or `:`.

### Proposed

Report a comment as `restating-comment` when all of these are true:

- It is one line, at column 0, and the next line, with no blank line between, opens `defn`, `defn-` or `defc`.
- The function has no docstring.
- It has 6 words or fewer, and no parenthesis, bracket, brace, `#`, `=`, `?`, `:`, backtick, URL, `TODO`, `FIXME` or
  ticket id.
- Every word that is not a stopword is, after stemming, one of the hyphen-separated parts of the name. `component` and
  `fn` are stopwords.

Do not read `defclass`, `def` or schemas: a comment there often heads a group of definitions.

Hint: "The comment repeats the name. Delete it, or write a docstring that says more."

Not in scope: a comment that describes the function and should be a docstring. It cannot be told apart from a section
label or a reason without "because".

<!-- SECTION:DESCRIPTION:END -->

## Definition of Done

<!-- DOD:BEGIN -->

- [ ] Tests cover each condition, and a section label, a reason, a `TODO` and a function with a docstring that stay
      unreported.
- [ ] Rule docs updated with an example.

<!-- DOD:END -->
