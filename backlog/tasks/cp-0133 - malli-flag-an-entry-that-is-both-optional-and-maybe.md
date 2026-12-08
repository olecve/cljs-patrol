---
id: CP-0133
title: "malli: flag an entry that is both optional and [:maybe]"
status: Idea
priority: low
labels: ["malli", "clj", "cljs"]
created_date: "2026-12-08"
updated_date: ""
references: []
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

A map entry marked `{:optional true}` with a `[:maybe …]` schema allows two ways to say "no value": a missing key and a
`nil`. Callers then have to handle both, and producers pick either:

```clojure
;; flagged
[:map
 [:nickname {:optional true} [:maybe :string]]]

;; fix: the key may be missing
[:map
 [:nickname {:optional true} :string]]

;; or: the key is present, and nil means no value
[:map
 [:nickname [:maybe :string]]]
```

### Fix

A cleanup rule for map schemas the Malli reader already recognizes. Let an entry opt out with a property, such as
`{:optional true ::allow-nil true}`, for a partial update where a missing key leaves a value alone and `nil` clears it.

<!-- SECTION:DESCRIPTION:END -->
