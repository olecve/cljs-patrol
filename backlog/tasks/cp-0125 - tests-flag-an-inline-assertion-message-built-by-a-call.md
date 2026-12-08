---
id: CP-0125
title: "tests: flag an inline assertion message built by a call"
status: Idea
priority: low
labels: ["tests", "clj", "cljs"]
created_date: "2026-12-08"
updated_date: ""
references: []
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

`assertion-message-inline` reports only a message written as a string literal. A message built by a call on the same
line is the same shape and is left alone:

```clojure
;; reported today
(is (= 3 (count items)) "three items")

;; not reported, same defect
(is (= 3 (count items)) (str "three items for " user-id))
```

### Fix

Also report a message that is a call (`str`, `format`, any list form) when it starts on the line where the expression
ends. A message named by a symbol stays alone, as documented. Update the rule doc.

<!-- SECTION:DESCRIPTION:END -->
