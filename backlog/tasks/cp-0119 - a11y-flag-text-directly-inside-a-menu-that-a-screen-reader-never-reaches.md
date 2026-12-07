---
id: CP-0119
title: "a11y: flag text directly inside a menu that a screen reader never reaches"
status: Idea
priority: medium
labels: ["a11y", "cljs"]
created_date: "2026-12-07"
updated_date: ""
references:
  - https://www.w3.org/TR/wai-aria-1.2/#menu
  - https://www.w3.org/WAI/ARIA/apg/patterns/menubar/
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

Text placed directly in a menu, beside its items, is never announced:

```clojure
;; config {:a11y {:menu-components {:content #{example.ui/menu-content}
;;                                  :items #{example.ui/menu-item example.ui/menu-label example.ui/menu-separator}}}}

;; flagged
[ui/menu-content
 [:p "Shared notes cannot be deleted."]
 [ui/menu-item {:on-select delete!} "Delete"]
 [ui/menu-item {:on-select rename!} "Rename"]]

;; fix: the note becomes part of the item it explains
[ui/menu-content
 [ui/menu-item {:on-select delete!
                :aria-describedby "delete-note"}
  "Delete"
  [:span {:id "delete-note"} "Shared notes cannot be deleted."]]
 [ui/menu-item {:on-select rename!} "Rename"]]
```

A `menu` owns only `menuitem`, `menuitemcheckbox`, `menuitemradio`, `group` and `separator` elements. Focus moves
between the items with the arrow keys, and a screen reader announces the focused item. A text child is not an item, so
focus never lands on it and it is never read.

### Why

The note usually carries a constraint the user needs before choosing an item. Sighted users see it; screen reader users
get the items without it.

### Fix

In the `a11y` group, report a string or a text element (`:p`, `:span`, `:div` with only text) written directly as a
child of a menu container:

- a component listed in a new `:a11y :menu-components` `:content` set (the shape follows `:tooltip-components`), or
- an element with `:role "menu"` or `"menubar"`.

A child that is a configured item, label or separator component, or an element with an item, `group` or `separator`
role, is fine. Hint: move the text into the accessible name or description of the item it explains, or drop it.

### Left alone

- Text inside an item, a group or a label component.
- A child component that is not configured: it may render an item, so it is not reported.
- A menu with no configured content component and no menu role.

<!-- SECTION:DESCRIPTION:END -->
