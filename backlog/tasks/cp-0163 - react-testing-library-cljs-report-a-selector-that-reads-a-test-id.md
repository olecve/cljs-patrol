---
id: CP-0163
title: "react-testing-library-cljs: report a selector in source code that reads a test id"
status: To Do
assignee: []
created_date: "2026-12-18T14:00:00Z"
labels:
  - react-testing-library-cljs
priority: medium
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

A `data-testid` is a hook for tests. When source code also selects on it, in a style or in a DOM lookup, a change to the
test id changes the app. The change looks safe from the tests, so nobody checks the styles or the focus:

```clojure
(defclass crate-button []
  ["svg:not([data-testid='crate-icon'])"
   {:filter "grayscale(1)"}])

(defn focus-crate-menu! []
  (some-> (.querySelector js/document "[data-testid=crate-menu]") .focus))
```

Add a rule, `test-id-selector`, to the `react-testing-library-cljs` group, which already knows test ids. It needs no
config, is in tier `cleanup` and is a warning by default.

It reports a string in a source file that holds `[data-testid`, with any case and any operator after it: `]`, `=`, `~=`,
`^=` and the others, quoted or not. A `str` fragment such as `"[data-testid='crate-cell-"` holds the prefix, so it is
reported too. One scan finds both style selectors and DOM lookups, with no need to know where the string goes.

### Flagged

```clojure
(defclass crate-icon-style []
  ["svg[data-testid='crate-icon']"
   {:color :inherit}])

(def crate-row-selector "[data-testid='crate-row'] textarea")

(defn crate-cell-selector [crate-id]
  (str "[data-testid='crate-cell-" crate-id "']"))
```

### Fix

Give the element its own attribute, or an `id`, and select on that:

```clojure
[icon {:data-crate-icon true
       :data-testid "crate-icon"}]

(defclass crate-icon-style []
  ["svg[data-crate-icon]"
   {:color :inherit}])
```

### Left alone

- Test files, by the `:tests :paths` that the `colors` group also reads: a test may query by test id, and the group's
  other rules cover that.
- Docstrings, which may name a selector.
- A `:data-testid` prop, a destructured `data-testid`, and an attribute name without the bracket, such as
  `(.getAttribute el "data-testid")`. Reading the attribute is a separate shape, for a later task if it shows up.

```clojure
[:div {:data-testid "crate-row"}]

(defn crate-row [{:keys [data-testid]}]
  [:div {:data-testid data-testid}])
```

<!-- SECTION:DESCRIPTION:END -->

## Definition of Done

<!-- DOD:BEGIN -->

- [ ] #1 After merge, delete the branch locally and on GitHub, and remove its worktree when the work used one

<!-- DOD:END -->
