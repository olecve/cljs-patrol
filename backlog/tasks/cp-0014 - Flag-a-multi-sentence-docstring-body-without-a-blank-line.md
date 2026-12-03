---
id: CP-0014
title: "Flag a multi-sentence docstring body without a blank line"
status: Idea
labels: ["docstrings", "clj", "cljs"]
created_date: ""
updated_date: "2026-12-03"
references: []
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

A docstring whose summary line is followed directly (no blank line) by two or more sentences makes the summary hard to
read as a summary. cljs-patrol's own CLAUDE.md has this rule, but nothing checks it.

### Why

A review of PR 153 caught it by hand in cljs-patrol's own source.

### Flagged

```clojure
(defn f
  "Reads the name of a control.
  A vector calling a local component is also read. Hidden text carries nothing."
  [x] …)
```

Also flagged, a predicate with its summary on line 1 and two body sentences right under it:

```clojure
(defn draft?
  "True when the document has unsaved changes.
  A document opened read-only is never a draft. Autosave clears the flag."
  [document]
  (:dirty? document))
```

### Fix

```clojure
  "Reads the name of a control.

  A vector calling a local component is also read. Hidden text carries nothing."
```

### Left alone

```clojure
;; summary alone; summary plus exactly one continuation sentence; any body after a blank line
```

### Notes

Sentence split: '. ' followed by an uppercase letter or backtick, ignoring e.g./i.e. and code spans. Dogfood on
cljs-patrol's own sources.
<!-- SECTION:DESCRIPTION:END -->
