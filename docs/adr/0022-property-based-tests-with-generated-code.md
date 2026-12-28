# ADR 0022: Test Rules With Generated Code

## Status

Proposed, 2026-12-28

## Context

Each rule test gives one input and checks one result, with `deftest` and `is`. The docs examples are tests too, as ADR
0004 says. These tests check only the inputs that a person writes. An input shape that nobody writes stays untested.

Review rounds find such shapes by hand. In three recent rules, the review found these problems after the rule tests
passed:

- A comment, a line break or a reader conditional inside an at-rule query changed the label of a finding. The label is
  part of the baseline key, so a change of layout made a baselined finding new.
- A vector in a `let` binding read as a Spade selector.
- A syntax-quoted form was read as code.

Each problem breaks a fact that must be true for every input. A test that names inputs cannot check a fact for every
input. A property-based test can: it generates many inputs, checks the fact for each, and shrinks a failing input to a
small one. `org.clojure/test.check` is the Clojure library for this. It runs in `clojure.test` with `defspec`.

The facts:

1. **No error.** The analysis of any form that parses ends without an error.
2. **Layout does not change a finding.** A change of indentation, blank lines or a comment between forms gives the same
   findings and the same baseline keys. The rows and columns can change.
3. **Code that does not run gives no finding.** A form in `(comment ...)`, after `#_` or in a quote gives no finding.
4. **A finding points into the file.** The row and the column of each finding are inside the file.

## Decision

Add property-based tests with `test.check`, next to the example tests. The example tests stay. They show what a rule
does, and the property-based tests check the facts that are true for all rules.

- **Library.** `org.clojure/test.check` in the `:test` alias. The release jar does not include it.
- **Generators.** One namespace, `test/cljs_patrol/generators.clj`, makes Clojure source as text: Hiccup elements, Spade
  styles, re-frame calls, `let` and `for` bindings, and random forms. Each generator gives text that parses.
- **Specs.** One `defspec` for each fact, in `test/cljs_patrol/properties_test.clj`. The specs run all groups with every
  rule on, the opt-in rules too, on an in-memory file system as ADR 0013 says.
- **Runs.** A fixed number of runs in CI. A failure report shows the seed, so the same run can be done again.
- **Failures.** The shrunk input of a failure becomes a `deftest` in the test file of the rule, next to the fix.

## Options

### Only example tests (rejected)

- Good, because the tests are simple to read and need no new library.
- Bad, because an input shape that nobody writes stays untested. The review rounds find these shapes late and by hand.

### Property-based tests with `test.check` (chosen)

- Good, because one spec checks a fact for many inputs, and a failure shrinks to a small input.
- Good, because the library is the standard one for Clojure, and it runs in `clojure.test`.
- Bad, because the generators are code to keep. A new rule shape, such as a new Hiccup form, needs a change to a
  generator before the specs can see it.
- Bad, because the specs make CI slower.

### Fuzzing with real source files (deferred)

- Good, because real files have shapes that a generator does not make.
- Bad, because the files must come from public projects, and a change to them changes the results.
- Revisit when the generators miss a class of problem that real files show.

## Consequences

- A rule change that breaks a fact for any generated input fails CI, even when no example test names that input.
- CI runs longer. The time is measured before the run count is fixed.
- A failure can be hard to read when the shrunk input is still large. The fix is a smaller generator, not a skipped
  spec.

## Confirmation

- `clojure -M:clj-kondo-deps:test` runs the four specs, and they pass.
- A mutant that changes a finding label on a change of layout makes the layout spec fail.
- The CI time of the specs is measured and written in an Outcome section.

## Implementation

1. Add `test.check`, the generators and the spec for fact 1.
2. Add the specs for facts 2, 3 and 4.

## Revisit when

- The specs add more than one minute to a CI run.
- A spec fails on a fact that a rule breaks on purpose. Then the fact is wrong, or the rule needs an exception.

## More Information

- The task: CP-0191.
- `test.check`: [README at v1.1.1](https://github.com/clojure/test.check/blob/v1.1.1/README.md)
- ADR 0004, the docs examples as tests: [0004-rule-docs-examples-are-tests.md](0004-rule-docs-examples-are-tests.md)
- ADR 0013, the in-memory file system:
  [0013-nio-paths-and-in-memory-test-file-system.md](0013-nio-paths-and-in-memory-test-file-system.md)
