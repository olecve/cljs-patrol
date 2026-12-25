---
id: CP-0187
title: "spade: report a text element selector nested in a style"
status: Done
assignee: []
created_date: "2026-12-24T16:00:00Z"
labels:
  - spade
priority: medium
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

A `defclass` or `defattrs` that styles nested elements by tag reaches into markup it does not own. The style breaks when
the markup changes, and the element gets styles that no class on it explains.

```clojure
;; reported
(defclass info-body []
  {:padding "8px"}
  [:p {:margin 0}]
  [:ul {:padding-left "16px"}
   [:li {:margin-bottom "4px"}]])

;; fix: give each element its own class
(defclass info-paragraph []
  {:margin 0})
```

Other tools: vanilla-extract makes every selector in a style target the element the style is on (`&`) and sends
descendant selectors to `globalStyle`. StyleX allows no descendant selectors at all. Stylelint's `selector-max-type`
limits type selectors and can ignore types by name.

Structure and controls are a different case: table parts under a table, list items under a list, an `svg` icon in a
button, or a `button` whose pointer events a wrapper turns off.

### Proposed

An opt-in rule (see CP-0185) in the `spade` group:

1. Report a selector vector in a `defclass` or `defattrs` whose selector starts with a text element: `p`, `span`, `div`,
   `h1` to `h6`, `label`, `a`, `strong` or `em`, including a pseudo-class such as `p:first-child`.
2. Leave alone `&` selectors, class selectors, and every other element.
3. Config replaces the element list, for example `:spade {:nested-text-elements #{"p" "span"}}`.

### Decisions

- `[:ul [:li]]` does not count: lists and tables are left alone.
- One finding per selector vector, so a baseline survives edits elsewhere in the style.

### Fix

The opt-in `:spade/nested-text-element` rule reports each selector vector with a keyword or string selector that starts
with a configured text element. Each finding identifies the style, the written selector and its parent selector path.
The default set leaves lists, tables, icons and controls alone, and `:spade :nested-text-elements` replaces that set.
The rule docs show how to give a paragraph its own class and apply it directly.

<!-- SECTION:DESCRIPTION:END -->

## Definition of Done

<!-- DOD:BEGIN -->

- [x] `[:p ...]`, `[:span ...]` and `[:h3 ...]` in a style are reported when the rule is on.
- [x] Table parts, list items, `svg`, `button`, `input` and `&` selectors are left alone.
- [x] The element list comes from config when set.
- [x] Rule docs show the fix with one class per element.

<!-- DOD:END -->
