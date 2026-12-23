---
id: CP-0179
title: "tests: flag a value checked only by a weak predicate"
status: Idea
assignee: []
created_date: "2026-12-23T14:00:00Z"
labels:
  - tests
priority: low
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

A test that checks a computed value only with a predicate such as `nat-int?` or `some?` accepts most wrong values. A bug
that turns the value into 0 still passes `(is (nat-int? …))`. When the test controls the input, the exact value is known
and can be asserted.

```clojure
;; flagged
(deftest unfinished-time-is-reported
  (let [result (summarize {:started 3 :ended 10})]
    (is (nat-int? (:unfinished-ms result)))))

;; fix
(deftest unfinished-time-is-reported
  (let [result (summarize {:started 3 :ended 10})]
    (is (= 7 (:unfinished-ms result)))))
```

A related flaky case: `(is (pos-int? elapsed-ms))` on a real measured time rounded to whole milliseconds fails when a
fast run takes 0 ms.

### Proposed

Report `(is (pred expr))` when `pred` is one of a fixed list (`some?`, `nat-int?`, `pos-int?`, `int?`, `number?`,
`string?`, `map?`, `seq`, `boolean?`), and no other assertion in the same `deftest` names the same `expr`. Compare
`expr` as a form, after reading local bindings.

Left alone:

```clojure
;; the value is checked again
(is (some? (:id user)))
(is (= "Ada" (:name user)))
(is (= user (find-user (:id user))))

;; a value the test does not control
(is (some? (random-uuid)))
```

### Open questions

- How to leave alone values the test cannot know: generated ids, timestamps, measured times. Proposed: leave alone a key
  or binding name that ends in `-id`, `id`, `-at`, `-ms` or `-time`, and calls to `random-uuid`, `System/*` and
  `js/Date`. This is a name heuristic, so the rule starts at `:warning` and off by default.
- Whether `seq` and `empty?` belong in the list. Proposed: `seq` yes, since a list of one wrong item passes it.
- Whether a check in a helper called from the test counts as another assertion. Proposed: no, only forms in the
  `deftest` body.
- Whether to report the flaky measured-time case on its own. Proposed: no, it is covered when the name heuristic is
  turned off.

<!-- SECTION:DESCRIPTION:END -->

## Definition of Done

<!-- DOD:BEGIN -->

- [ ] Tests cover each predicate, a value checked again, a generated value, a name on the leave-alone list and a
      `:lint-as` wrapper of `is`.
- [ ] Rule docs updated, with the exact-value fix.

<!-- DOD:END -->
