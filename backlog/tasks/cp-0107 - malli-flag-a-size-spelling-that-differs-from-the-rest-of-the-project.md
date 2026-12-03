---
id: CP-0107
title: "malli: flag a size spelling that differs from the rest of the project"
status: Idea
priority: low
labels: ["idioms", "clj", "cljs"]
created_date: "2026-12-03"
updated_date: "2026-12-03"
references: []
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

Components describe their size with a Malli enum, and the spelling drifts: one component takes `:small`, the next `:sm`,
another `:s`.

```clojure
;; most components
[:size {:optional true}
 [:enum :small :medium :large]]

;; flagged: :sm and :md, while the rest of the project says :small and :medium
[:size {:optional true}
 [:enum :sm :md]]

;; fix
[:size {:optional true}
 [:enum :small :medium]]
```

Left alone:

```clojure
;; one spelling across the project, whichever it is
[:size [:enum :s :m :l]]

;; another key
[:variant [:enum :sm :md]]
```

### Why

Two spellings of the same scale make every caller look up which one a component takes. The rule is about consistency,
not about one scale being right.

### Fix

Compare the project with itself, with no setup:

- Collect every Malli `[:enum …]` under the same key across the run (`:size` by default).
- Group the values with a built-in table of spellings that mean the same size: `:xs` / `:extra-small`, `:s` / `:sm` /
  `:small`, `:m` / `:md` / `:medium`, `:l` / `:lg` / `:large`, `:xl` / `:extra-large`.
- When the project uses more than one spelling for the same size, report each use of the less common one. The hint names
  the spelling the rest of the project uses.

Cleanup tier, so it fails a run only when a project lists it in `--fail-on`.

Optional config:

- the allowed spelling, to check the first component too;
- more keys than `:size`, such as `:spacing` or `:gap`.

### Notes

Decide the group: Malli schemas exist in both Clojure and ClojureScript code, so `idioms` fits; a component-props group
would be ClojureScript only. On a tie between two spellings, report neither and say so in the docs.

### Decisions

Settle these before starting:

- **Group:** `idioms`, or a new `malli` group if more Malli rules follow.
- **Tie:** when two spellings are equally common, report neither and say so in the docs. Proposed: yes.
- **Synonym table:** built in, with config to add entries.

Plan: a run-wide check that collects every `[:enum …]` under the configured keys, groups the values by meaning and
reports the less common spelling.

<!-- SECTION:DESCRIPTION:END -->
