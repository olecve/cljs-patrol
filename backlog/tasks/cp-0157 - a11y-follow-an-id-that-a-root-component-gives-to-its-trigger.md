---
id: CP-0157
title: "a11y: follow an id that a root component gives to its trigger"
status: Idea
assignee: []
created_date: "2026-12-16T14:55:00Z"
labels:
  - a11y
dependencies: []
priority: medium
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

A compound select takes its `:id` on the root component and gives it to the trigger. A label that points at this id
names the trigger. `missing-accessible-name` reads only the props of the trigger, so it reports a control that has a
name.

### Reported today, but named

```clojure
;; config {:a11y {:component-aliases {my.ui.select/trigger :combobox}}}
[:div
 [:label {:for "size"} "Size"]
 [select/root {:id "size"}
  [select/trigger {:placeholder "Pick"}]]]

;; the id comes from a field wrapper in :label-components
(defn size-picker [{:keys [id]}]
  [select/root {:id id}
   [select/trigger {:placeholder "Pick"}]])

[field/field {:label "Size"} [size-picker]]
```

### Must stay reported

```clojure
;; the root has no id
[select/root {:value size}
 [select/trigger {:placeholder "Pick"}]]

;; no label points at the id
[select/root {:id "size"}
 [select/trigger {:placeholder "Pick"}]]
```

### Idea

Let the config name the root component that gives its `:id` to the trigger. The rule then reads the id of the root as
the id of the trigger, and the id rules that exist today decide. A computed id is left alone, as for a `:textarea`.

### Open questions

- What is the config key, and does it belong in `:component-aliases`?
- Must the trigger be a direct child of the root?

<!-- SECTION:DESCRIPTION:END -->

## Definition of Done

<!-- DOD:BEGIN -->

- [ ] #1 After merge, delete the branch locally and on GitHub, and remove its worktree when the work used one

<!-- DOD:END -->
