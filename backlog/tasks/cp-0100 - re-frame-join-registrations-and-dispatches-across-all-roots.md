---
id: CP-0100
title: "re-frame: join registrations and dispatches across all roots"
status: Done
labels: ["re-frame"]
created_date: "2026-12-03"
updated_date: "2026-12-03"
references: []
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

When a run gets more than one root, such as `src test`, the `re-frame` group decides `unused-events` and
`phantom-events` from each root's own evidence. An event registered in one root and dispatched from another is reported
as both unused and never registered:

```clojure
;; src/app/events.cljs
(ns app.events
  (:require
   [re-frame.core :refer [reg-event-fx]]))

(reg-event-fx
 ::save
 (fn [_ _]
   {}))

;; test/app/events_test.cljs
(ns app.events-test
  (:require
   [app.events :as events]
   [re-frame.core :refer [dispatch]]))

(defn save! []
  (dispatch [::events/save]))
```

`cljs-patrol src test` reports `:app.events/save` as `unused-events` in `src` and `phantom-events` in `test`.
`cljs-patrol .` reports nothing, which is right.

### Why

Projects commonly pass their source and test folders as separate roots. Both findings are false, and the same root split
can hide real ones. The result must not depend on how the folders are passed.

### Fix

`core/run-all` already hands every group `:declarations-in-run` and `:usages-in-run`, the evidence from all roots. Make
the `re-frame` rules decide from that evidence, and keep reporting each finding in the root where it sits. Check the
subscription rules (`unused-subs`, `phantom-subs`) and any other `re-frame` rule that joins registrations and uses
across files, and every other group that decides from cross-file evidence.

### Notes

Acceptance: for each test project and each real project checked, the findings of `src test` passed as two roots equal
the findings of their common parent passed as one root, apart from the paths.

<!-- SECTION:DESCRIPTION:END -->
