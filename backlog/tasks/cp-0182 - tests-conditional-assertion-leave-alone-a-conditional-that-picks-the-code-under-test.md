---
id: CP-0182
title: "tests: conditional-assertion leaves alone a conditional that picks the code under test"
status: Done
assignee: []
created_date: "2026-12-24T12:00:00Z"
labels:
  - tests
priority: medium
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

`conditional-assertion` reports a conditional inside an `is` that only picks which code to run. The `is` always runs and
the expected value is stated, so nothing is computed or skipped.

```clojure
;; 1. the body of thrown-with-msg? is the code under test, never the expected value
(is (thrown-with-msg? clojure.lang.ExceptionInfo #"cancelled"
                      (if children?
                        (run-in-children {} '[a b] [])
                        (run '[a b] []))))

;; 2. the expected value is a local from the table; the conditional picks the call
(doseq [[children? expected-exit] [[true 2] [false 3]]]
  (is (= expected-exit
         (if children?
           (run-in-children {} '[a b] [])
           (run '[a b] [])))))
```

### Proposed

1. Leave alone a conditional in the body of `thrown?` and `thrown-with-msg?`, after the class and the pattern. The
   expectation is the class and the message, so the body is always the actual side. This one is safe.
2. In a core comparison (`=`, `not=`, `==`), leave alone a conditional when another argument is a plain local symbol and
   every branch of the conditional is a call. Keep the finding when a branch is a literal, as in
   `(is (= actual (if owner? "You" "Them")))`, which works out the expected value.

### Open questions

- Shape 2 can miss a computed expectation made from calls, such as
  `(is (= actual (if owner? (label :you) (label :them))))`. Is that miss acceptable, as a false finding costs more than
  a missed one? Proposed: yes.
- Whether `(let [actual (if children? (run-in-children …) (run …))] (is (= expected-exit actual)))` is already left
  alone. If so, the docs can name it as the rewrite until shape 2 lands.

### Fix

Both shapes are left alone. In a bare `thrown?` and `thrown-with-msg?`, every argument after the class and the pattern
is the actual side. In a resolved core comparison of exactly two arguments, an `if` or `if-not` whose two branches are
both calls is the actual side when the other argument is a symbol without a namespace. A branch that works out a value
in place keeps the finding: a literal, a quoted form, `let`, `letfn`, `do`, `fn`, `loop`, `for`, `or`, `and`, `cond->`,
`cond->>` or a conditional, unqualified or from core. So do a `when` guard, a one-branch `if`, a qualified name and a
comparison of three arguments. Accepted misses: calls that compute the expected value, a threading macro, `binding` or
`doto` in a branch, and a conditional nested in the left-alone `if`.

<!-- SECTION:DESCRIPTION:END -->

## Definition of Done

<!-- DOD:BEGIN -->

- [x] Both examples above give no finding.
- [x] `(is (= (if admin? :allowed :denied) (permission user)))` and `(is (= actual (if owner? "You" "Them")))` still
      give one.
- [x] A guard around the whole `is` still reports.
- [x] Rule docs list both new left-alone cases.

<!-- DOD:END -->
