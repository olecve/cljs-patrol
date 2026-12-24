---
id: CP-0180
title: "Parser: read a symbol with a numeric name, like test/5"
status: Done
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

### Fix

rewrite-clj 1.1.47 brings tools.reader 1.3.6, which rejects the symbol. tools.reader 1.5.0 and later read it, so
`deps.edn` pins tools.reader 1.6.0, the version that the latest rewrite-clj uses.

tools.reader 1.6.0 also reads `:foo/5`, which Clojure rejects. Reading more than Clojure does is safe for a checker.

The tests did not catch the bug, because malli, a test dependency, brings tools.reader 1.5.2 into the test classpath.
The release build reads only `:deps`, so it used 1.3.6.

<!-- SECTION:DESCRIPTION:END -->

## Definition of Done

<!-- DOD:BEGIN -->

- [x] A file with `'test/5` is read, and its other findings are reported. The test fails on tools.reader 1.3.6.
- [x] The findings on a large real codebase are the same with the old and the new reader.

<!-- DOD:END -->
