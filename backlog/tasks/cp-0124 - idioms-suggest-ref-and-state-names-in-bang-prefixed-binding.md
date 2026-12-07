---
id: CP-0124
title: "idioms: suggest ref and state names in bang-prefixed-binding"
status: Done
labels: ["idioms", "clj", "cljs"]
created_date: "2026-12-07"
updated_date: "2026-12-07"
references:
  - https://github.com/olecve/cljs-patrol/pull/209
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Done

Merged in PR 209. `bang-prefixed-binding` keeps its findings; only the hint changes. It suggests:

- `root-ref` for a binding with a ref initializer (`use-ref`, `useRef`, `create-ref`, `createRef`) or one used in a
  Hiccup `:ref` prop;
- the plain name otherwise, and "pick another name." when the suggestion is taken or the reader views disagree.

For a `:keys`, `:syms` or `:strs` entry it adds that the key changes too, written as the source writes it
(`:app/!source`, `::!source`, `"foo/!source"`), so it is renamed where the map is built.

A first version also suggested `open-state` for an atom whose plain name is taken. A follow-up removed it: `-state` is
not a common way to rename a taken name in Clojure code, so the hint now only asks for another name.

<!-- SECTION:DESCRIPTION:END -->
