---
id: CP-0112
title: "a11y: flag an accordion with a single item"
status: Idea
priority: medium
labels: ["a11y", "cljs"]
created_date: "2026-12-04"
updated_date: "2026-12-04"
references: []
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

An accordion with exactly one item is a disclosure. The accordion pattern adds a heading around each trigger, often at a
fixed level, which can break the page's heading outline. A disclosure, a single trigger that shows and hides content, is
the right primitive.

```clojure
;; flagged
[accordion/root {:type :single}
 [accordion/item {:value "details"}
  [accordion/header
   [accordion/trigger "Details"]]
  [accordion/content
   body]]]

;; fix
[collapsible/root
 [collapsible/trigger "Details"]
 [collapsible/content
  body]]
```

Left alone:

```clojure
;; items built from data
[accordion/root {:type :single}
 (for [{:keys [id title body]} sections]
   ^{:key id}
   [accordion/item {:value id}
    [accordion/header
     [accordion/trigger title]]
    [accordion/content
     body]])]
```

### Why

A heading for one collapsible section adds a level to the outline that the page did not ask for, and screen reader users
who move by headings meet a heading for a single toggle.

### Fix

Report a literal accordion root with exactly one literal item child. The components come from config, in the style of
`:component-aliases`:

```clojure
{:a11y {:accordion {:root my.ui.accordion/root
                    :item my.ui.accordion/item}}}
```

Off unless the accordion components are configured.

### Decisions

Settle these before starting:

- **Unreadable children:** leave the root alone when any child comes from `for`, `map`, a conditional or a call the rule
  cannot read. Proposed: yes.
- **Native elements:** also report a `[:details]` group or an ARIA accordion built from native elements, or only
  configured components. Proposed: configured components first.

<!-- SECTION:DESCRIPTION:END -->
