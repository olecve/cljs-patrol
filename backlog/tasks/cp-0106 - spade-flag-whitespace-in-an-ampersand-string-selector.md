---
id: CP-0106
title: "spade: flag whitespace in a & string selector, and split selector lists"
status: Idea
priority: high
labels: ["spade", "cljs"]
created_date: "2026-12-03"
updated_date: "2026-12-03"
references: []
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

Garden replaces `&` in a string selector with the parent class only when the whole string matches its parent-selector
pattern. Upstream Garden (1.3.10, the version Spade 2.0.0 depends on) uses `#"^&(?:\S+)?$"`: any whitespace in the
string leaves a literal `&` in the CSS, and the rule matches nothing.

```clojure
;; flagged: compiles to .menu-list &>li
(defclass menu-list []
  ["& > li"
   {:margin 0}])

;; flagged: compiles to .card &:has(.button [aria-expanded=true])
(defclass card-style []
  ["&:has(.button [aria-expanded=true])"
   {:background :gray}])

;; flagged: compiles to .badge &:hover,&:focus-visible
(defclass badge []
  ["&:hover, &:focus-visible"
   {:outline "2px solid"}])

;; fix: a child selector needs no &
(defclass menu-list []
  ["> li"
   {:margin 0}])

;; fix: one string per selector
(defclass badge []
  ["&:hover" "&:focus-visible"
   {:outline "2px solid"}])
```

Left alone:

```clojure
(defclass badge []
  ["&:not([data-disabled]):hover"
   {:color :blue}])
```

Some Garden forks use `#"^&.+|^&$"` instead. There a leading `&` is replaced even with whitespace after it, and only a
later `&`, as in a selector list, stays literal. `spade-ampersand-not-at-start` already reports that later `&`, but its
hint moves the `&` to the front, which does not fit a list.

### Why

The style silently does not apply. Nothing fails at compile time or at runtime.

### Fix

- Report a string selector that starts with `&` and contains whitespace, at any nesting depth in `defclass` and
  `defattrs`. The hint names the rewrite for the shape: drop the `&` before a combinator (`"> li"`), split a selector
  list into one string per selector, or, for whitespace inside `:has(...)` or `:is(...)`, write the selector without the
  `&` as a nested rule where Garden supports it.
- A config option for projects on a fork that replaces a leading `&` with whitespace after it: the rule then reports
  only the selector-list case.
- In `spade-ampersand-not-at-start`, the hint for a comma-separated list suggests one string per selector.

### Notes

Checked by compiling with both: upstream garden 1.3.10 (`src/garden/compiler.cljc`, `parent-selector-re`) breaks all
three flagged examples; a fork with the `^&.+` pattern breaks only the list. Decide whether this is a new rule or an
option of `spade-ampersand-not-at-start`. Find a whitespace-free rewrite for a descendant combinator inside `:has(...)`
before writing its hint; if none exists on upstream Garden, the hint says so.

### Decisions

Settle these before starting:

- **Rule or option:** proposed a new rule, `spade-ampersand-whitespace`, plus a config key such as
  `:spade {:garden-parent-selector :leading}` for forks; with it the rule reports only the selector-list case.
  `--disable` works per group, so a per-rule switch needs that key.
- **`:has` descendants:** before writing that hint, check whether any form compiles correctly on upstream Garden 1.3.10,
  such as a keyword selector or `garden.selectors`.
- **Tests:** verify each hint by compiling with both Garden versions.

Plan: a check next to `spade-ampersand-not-at-start`, at every nesting depth of `defclass` and `defattrs`.

<!-- SECTION:DESCRIPTION:END -->
