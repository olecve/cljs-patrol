---
id: CP-0156
title: "a11y: ask a native input and select for a name"
status: Next
assignee: []
created_date: "2026-12-16T14:50:00Z"
labels:
  - a11y
dependencies: []
priority: high
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

`missing-accessible-name` asks a native `[:textarea …]` for a name, but not a native `[:input …]` or `[:select …]`. A
screen reader announces these as "checkbox" or "slider" and does not say what they are for.

### Flagged

```clojure
[:input {:type "range" :min 0 :max 10}]

[:input {:type "checkbox" :checked muted?}]

[:input {:placeholder "City"}]

[:select [:option "Small"] [:option "Large"]]
```

### Left alone

```clojure
[:input {:aria-label "Volume" :type "range"}]

[:label "City" [:input {:type "text"}]]

[:div
 [:label {:for "city"} "City"]
 [:input {:id "city" :type "text"}]]

;; hidden from everyone
[:input {:type "hidden" :value token}]
[:input {:hidden true :type "file"}]

;; a button type, which takes its name in other ways
[:input {:type "submit" :value "Save"}]

;; a type that cannot be read
[:input {:type input-type}]

;; a nested selector in a style
(defclass row-style []
  {:display :flex}
  [:input {:width "100%"}])
```

### Scope

- Use the rules that `:textarea` has for labels, ids, `:label-components`, `:aria-hidden` and props that cannot be read.
- `:placeholder` is not a name, as for `:textarea`.
- Count the new findings on large projects before the release, and read each one.

### Open questions

- `:title` can name an input. Is it enough, or does the rule ask for a label?
- Do the button types `submit`, `reset`, `button` and `image` belong to this rule or to the one for empty buttons?
- Is this a change of the rule, or a new rule that a project can turn on alone? A change can add many findings.

<!-- SECTION:DESCRIPTION:END -->

## Definition of Done

<!-- DOD:BEGIN -->

- [ ] #1 After merge, delete the branch locally and on GitHub, and remove its worktree when the work used one

<!-- DOD:END -->
