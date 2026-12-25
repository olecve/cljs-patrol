---
id: CP-0184
title: "tests: flag a computed color compared with a color literal"
status: Done
assignee: []
created_date: "2026-12-24T14:00:00Z"
labels:
  - tests
  - colors
priority: low
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

A component test that checks a color often compares the computed style with the value the token has today. The test is
about which token the component uses, but it pins the token's value. A palette change breaks every such test, although
no component changed, and someone updates the literals by hand.

```clojure
;; flagged
(deftest banner-uses-notice-edge
  (render! [banner {:kind :notice}])
  (let [style (js/getComputedStyle (s/get-by-role "status"))]
    (is (= "rgb(245, 166, 35)" (.-borderTopColor style)))))

;; fix: resolve the token in the same browser, so both sides are computed colors
(deftest banner-uses-notice-edge
  (render! [banner {:kind :notice}])
  (let [style (js/getComputedStyle (s/get-by-role "status"))]
    (is (= (test-utils/token-color tokens/notice-edge) (.-borderTopColor style)))))
```

`token-color` paints a hidden element with the token's CSS variable and reads its computed color. The color rule reads
`rgb(` and `rgba(` literals, but it skips test files, so this case has no rule today.

### Proposed

In test files, report `(= literal expr)` or `(= expr literal)` inside an assertion when:

- `literal` is a color string (`#rgb`, `#rrggbb`, `rgb(...)`, `rgba(...)`, `hsl(...)`, `hsla(...)`), and
- `expr` reads a color from a computed style: a `.-<name>Color` or `.-color` field, or
  `(.getPropertyValue x "<name>-color")` or `"color"`, on a value bound from `js/getComputedStyle` or read through it.

The hint names the fix: compare with the token, resolved in the browser, through a helper the project names in config.

Left alone:

```clojure
;; no color: transparent is not a token
(is (= "rgba(0, 0, 0, 0)" (.-backgroundColor style)))

;; a value the code sets as a literal, not a token
(is (= "rgb(255, 255, 255)" (.-backgroundColor paper-style)))
```

### Open questions

- How to tell a literal on purpose from a pinned token value. Proposed: leave alone transparent, pure white and pure
  black, and a literal that also appears in the namespace under test. Start at `:warning`, off by default.
- Whether the rule needs the helper name in config (`:tests :token-color-fns`), so the hint can name it. Proposed: yes,
  optional; without it the hint describes the helper.
- Whether to read `getComputedStyle` through a `let` binding only, or also through a helper that wraps it. Proposed: a
  `let` binding and a direct call only.

### Fix

`computed-color-literal` is an opt-in cleanup rule. Enable it with `{:rules {:tests/computed-color-literal :warning}}`.
It leaves black and white alone, whatever their alpha. It also leaves alone every assertion in a test that sets a style
or writes a color anywhere else, in any string. The test counts with its file's `use-fixtures` forms and the same-file
definitions they name, followed transitively. Later rounds kept finding rarer ways to set a color; the rule docs list
the ones still not seen. Review rounds kept finding spellings that a same-color match missed, so the guard asks only
whether the test sets styles or colors at all. A test that asserts two colors is missed. A color that appears only in
the namespace under test still counts.

The rule reads color fields and `getPropertyValue` calls on `(js/getComputedStyle …)` and
`(.getComputedStyle js/window …)`, directly or through a name bound by `let`, `when-let` or `if-let`. It does not follow
helper calls or threading macros, and skips custom properties such as `--brand-color`. The hint describes resolving the
token in the browser. The helper name needs no configuration for this version.

<!-- SECTION:DESCRIPTION:END -->

## Definition of Done

<!-- DOD:BEGIN -->

- [x] Tests cover each literal form, a field read, a `getPropertyValue` read, a literal on either side of `=`, each
      left-alone case, and a `:lint-as` wrapper of `is`.
- [x] Rule docs updated, with the token fix and the helper.

<!-- DOD:END -->
