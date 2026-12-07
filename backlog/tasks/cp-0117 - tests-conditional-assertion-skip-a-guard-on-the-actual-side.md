---
id: CP-0117
title: "tests: conditional-assertion skips a guard on the actual side of a comparison"
status: Done
priority: medium
labels: ["tests", "clj", "cljs"]
created_date: "2026-12-04"
updated_date: "2026-12-07"
references:
  - https://github.com/olecve/cljs-patrol/pull/207
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

`conditional-assertion` reports every conditional inside an `is` as "The expected value is computed here". A conditional
that guards the actual value is reported too, although the expected value is a literal:

```clojure
(deftest parse-failure-reports-its-code
  (let [result (parse-order "")]
    (is (= :order/empty
           (when (map? result)
             (:code result))))))
```

The `when` only keeps the call safe. When `result` is not a map, the `when` returns nil, the `=` fails, and the test
fails. Nothing is skipped and the expected value is stated, so the hint is wrong and the finding is noise.

### Why

A false positive on a correct test teaches people to ignore the rule. The rule is in the `tests` group, which is on in
both languages.

### Fix

In `conditional-in-assertion`, when the assertion is a comparison (`=`, `not=`, `==`), ignore a conditional that sits
inside an argument when another argument of the same comparison is a literal: a string, number, keyword, boolean, nil,
or a collection of literals. The literal is the expected value, so the conditional is on the actual side. Keep the
finding when no argument is a literal, and keep the `:picks` and `:skips` findings unchanged.

### Tests

- The example above: no finding.
- `(is (= (if admin? :allowed :denied) (permission user)))`: still a finding.
- `(is (= #{:a} (when (seq xs) (set xs))))`: no finding, since the set of literals is the expected value.
- A guard around the whole `is` still reports `:skips`.

<!-- SECTION:DESCRIPTION:END -->
