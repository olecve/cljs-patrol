---
id: CP-0178
title: "idioms: flag ex-message used as a value with no fallback"
status: Idea
assignee: []
created_date: "2026-12-23T14:00:00Z"
labels:
  - idioms
priority: low
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

`ex-message` returns nil for many JVM errors, such as a bare `NullPointerException` or a `StackOverflowError`. Code that
builds text or data from it then loses the cause: the text ends after the colon, and the key holds nil, so a check on
the key takes the wrong branch.

```clojure
;; flagged
(catch Exception error
  (assoc result :restore-error (ex-message error)))

(catch Exception error
  (log/error (str "restore failed: " (ex-message error))))

;; fix
(catch Exception error
  (assoc result :restore-error (or (ex-message error) (.getName (class error)))))
```

### Proposed

Report `(ex-message x)` when its value is an argument of `str` or `format`, a value in `assoc`, `assoc-in`, `hash-map`
or a map literal, or the return value of a `catch` body. Read the enclosing forms, so a fallback around the call clears
it.

Left alone:

```clojure
;; a fallback
(or (ex-message error) (.getName (class error)))

;; the nil case is handled
(when-let [message (ex-message error)]
  (show-error! message))

;; the error class always has a message: ex-info takes one
(catch clojure.lang.ExceptionInfo error
  (assoc result :error (ex-message error)))
```

### Open questions

- Whether a log call counts. The text loses the cause there too, but loggers often print the error itself next to it.
  Proposed: count `str` and `format` inside a log call, leave a bare `(log/error (ex-message error))` alone only when
  the error is passed as well.
- Whether `some->` and `if-let` count as handling nil. Proposed: yes.
- ClojureScript: `ex-message` of a JS error is its `.message`, which is often set. Proposed: `.clj` and `.cljc` only at
  first.
- Whether an `ExceptionInfo` caught as `Exception` can be told apart. Proposed: no, the rule reads only the `catch`
  class.

<!-- SECTION:DESCRIPTION:END -->

## Definition of Done

<!-- DOD:BEGIN -->

- [ ] Tests cover `str`, `format`, `assoc`, a map literal and a `catch` return, and leave alone `or`, `when-let`,
      `if-let`, `some->` and a `catch` of `ExceptionInfo`.
- [ ] Rule docs updated, with the `or` fix.

<!-- DOD:END -->
