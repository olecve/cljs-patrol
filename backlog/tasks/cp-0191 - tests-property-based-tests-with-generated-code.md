---
id: CP-0191
title: "tests: property-based tests with generated code"
status: To Do
assignee: []
created_date: "2026-12-28T12:00:00Z"
labels:
  - tests
priority: medium
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

Each rule test gives one input and checks one result. An input shape that no test names stays untested. The review
rounds of recent rules found such shapes by hand: a comment, a line break or a reader conditional inside a form changed
a finding label and its baseline key, and a vector in a binding position read as a selector.

Some facts must be true for every input, not only for the inputs that a test names:

- The analysis of any form ends without an error.
- A change of layout, such as indentation, blank lines or a comment between forms, gives the same findings and the same
  baseline keys.
- Code that does not run, such as a form in `(comment ...)`, after `#_` or in a quote, gives no finding.
- Each finding points at a row and a column inside the file.

### Proposed

Add property-based tests with `org.clojure/test.check`, as ADR 0022 proposes:

1. Add `org.clojure/test.check` to the `:test` alias.
2. Add generators for Clojure source: Hiccup elements, Spade styles, re-frame calls, `let` and `for` bindings, and
   random forms. Each generator gives text that parses.
3. Add one `defspec` for each fact above. Run all groups with every rule on, including the opt-in rules.
4. Use a fixed number of runs in CI and a fixed seed for each failure report, so that a failure can be run again.

### Open questions

- How many runs keep CI under one extra minute? Measure on the CI runner before the number is fixed.
- Does a failure that the tests find get a normal test? Proposed: yes. The shrunk input becomes a `deftest` in the test
  file of the rule, next to the fix.

<!-- SECTION:DESCRIPTION:END -->

## Definition of Done

<!-- DOD:BEGIN -->

- [ ] `test.check` is in the `:test` alias, and `clojure -M:clj-kondo-deps:test` runs the new specs.
- [ ] Each of the four facts has a `defspec` that passes.
- [ ] A broken rule that changes a label on a layout change makes the layout spec fail. Check it with a mutant.
- [ ] The CI time of the specs is measured and written in the ADR.

<!-- DOD:END -->
