---
id: CP-0142
title: "reagent: flag a ref written during render"
status: Idea
assignee: []
created_date: "2026-12-11T10:20:49Z"
labels:
  - reagent
dependencies: []
priority: medium
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

A component writes a React ref's `current` while it renders, and nothing flags it:

```clojure
(defc photo-strip []
  (let [{:keys [ref width]} (use-element-size)
        zoomed? @(subscribe [::zoomed?])
        last-mode (use-ref :solo)
        needed (+ (or width 0)
                  (if (and zoomed? (= :split (.-current last-mode))) 300 0))
        mode (if (>= needed 900) :split :solo)]
    (set! (.-current last-mode) mode)
    [viewer-frame {:aside (when (= :split mode) [zoom-preview])}
     [thumbnails {:ref ref}]]))
```

React asks components not to write or read `ref.current` during rendering, apart from lazy initialization. A render that
React discards, such as a StrictMode double render, a transition or an error-boundary retry, still leaves its value in
the ref, and the next render reads it. Here the ref carries the mode from one render to the next. A discarded render can
leave a mode that the next render did not compute, so the strip switches to `:solo` for one render and the preview
unmounts and mounts again. The mode is state, so `use-state` set in an effect is the safe form.

### Fix

A finding for `(set! (.-current x) ...)` evaluated in a function component's body during render: in the body itself or
its `let` bindings, outside any `fn`, `#(...)`, hook callback or event handler.

Left alone:

- lazy initialization, `(when (nil? (.-current r)) (set! (.-current r) ...))`, which React allows
- writes inside `fn` or `#(...)` literals, hook callbacks (`use-effect`, `use-layout-effect`, `use-callback`) and
  handlers
- writes to `.-current` of something that is not a ref, where the rule can tell

<!-- SECTION:DESCRIPTION:END -->

## Definition of Done

<!-- DOD:BEGIN -->

- [ ] #1 After merge, delete the branch locally and on GitHub, and remove its worktree when the work used one

<!-- DOD:END -->
