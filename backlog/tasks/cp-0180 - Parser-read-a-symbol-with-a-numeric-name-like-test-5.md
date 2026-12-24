---
id: CP-0180
title: "Parser: read a symbol with a numeric name, like test/5"
status: To Do
assignee: []
created_date: "2026-12-24T09:00:00Z"
labels:
  - parser
priority: medium
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

Clojure 1.12 reads a qualified symbol whose name starts with a digit. The cljs-patrol reader does not, so it skips the
whole file with a warning.

```clojure
;; Clojure 1.12 reads this
(is (= {:test 'test/5} (run-one)))
```

```
WARN: could not parse test/a_test.clj : Invalid symbol: test/5.
```

Clojure still rejects the keyword form, `:foo/5`, so only symbols need the change.

### Proposed

Read `ns/5` as a symbol, as Clojure 1.12 does. Find out whether the error comes from rewrite-clj or from its use of
tools.reader, and whether a newer version reads it. If neither does, parse the token in cljs-patrol before the reader
rejects it.

<!-- SECTION:DESCRIPTION:END -->

## Definition of Done

<!-- DOD:BEGIN -->

- [ ] A file with `'test/5` is read, and its other findings are reported.
- [ ] A file with `:foo/5` still gives the warning, as Clojure rejects it.

<!-- DOD:END -->
