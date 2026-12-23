---
id: CP-0177
title: "tests: flag an (is false) guard after a call that must throw"
status: Idea
assignee: []
created_date: "2026-12-23T09:00:00Z"
labels:
  - tests
priority: low
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

A test that expects a call to throw sometimes wraps the call in `try`, puts `(is false "…")` after it, and reads the
error in `catch`. The guard message has to say what was expected, and the `catch` also takes an error that comes from
the setup instead of from the call. `thrown?` and `thrown-with-msg?` say the same thing in the assertion itself, and
`is` returns the error they catch.

```clojure
;; flagged
(deftest parse-rejects-text
  (try
    (parse-price "free")
    (is false "expected parse-price to throw")
    (catch Exception error
      (is (= :invalid-price (:type (ex-data error)))))))

;; fix
(deftest parse-rejects-text
  (let [error (is (thrown? Exception (parse-price "free")))]
    (is (= :invalid-price (:type (ex-data error))))))
```

### Proposed

Report a `try` with at least one `catch` clause whose body, before the first `catch` or `finally`, ends with
`(is false …)` or `(is false)`, and has at least one form before it. Read `is` as for the other `tests` rules, with
`:lint-as` wrappers. In ClojureScript, `(catch :default …)` and `(catch js/Error …)` count.

Left alone:

```clojure
;; a stub that must not be called: no try, nothing to throw
(with-redefs [send-email! (fn [_] (is false "no email is sent"))]
  (cancel-order! order))

;; a try with no catch: an error fails the test, as it should
(try
  (reset! server (start-server!))
  (is (running? @server))
  (finally (stop-server!)))
```

### Open questions

- Whether `(is nil …)` and `(is (= 1 2) …)` count as the guard. Proposed: no, only a literal `false`.
- Whether a `catch` that throws again is left alone, since the test then does not expect the error. Proposed: yes.

<!-- SECTION:DESCRIPTION:END -->

## Definition of Done

<!-- DOD:BEGIN -->

- [ ] Tests cover a JVM and a ClojureScript catch, a guard with and without a message, a stub guard, a try with no
      catch, a catch that throws again, and a `:lint-as` wrapper.
- [ ] Rule docs updated, with the `thrown?` fix.

<!-- DOD:END -->
