---
id: CP-0187
title: "spade: report a text element selector nested in a style"
status: Idea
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

An experimental rule (see CP-0185) in the `spade` group:

1. Report a selector vector in a `defclass` or `defattrs` whose selector starts with a text element: `p`, `span`, `div`,
   `h1` to `h6`, `label`, `a`, `strong` or `em`, including a pseudo-class such as `p:first-child`.
2. Leave alone `&` selectors, class selectors, and every other element.
3. Config replaces the element list, for example `:spade {:nested-text-elements #{"p" "span"}}`.

### Open questions

- Should `[:ul [:li]]` count when the style is on the list's own element, as in the example? Proposed: no, leave lists
  and tables alone.
- One finding per selector, or one per style? Proposed: per selector, so a baseline survives edits elsewhere in the
  style.

<!-- SECTION:DESCRIPTION:END -->

## Definition of Done

<!-- DOD:BEGIN -->

- [ ] `[:p ...]`, `[:span ...]` and `[:h3 ...]` in a style are reported when the rule is on.
- [ ] Table parts, list items, `svg`, `button`, `input` and `&` selectors are left alone.
- [ ] The element list comes from config when set.
- [ ] Rule docs show the fix with one class per element.

<!-- DOD:END -->
