# ADR 0021: Check CSS Variables Where They Are Set

## Status

Accepted, 2026-12-17 (proposed 2026-12-17)

## Outcome

2026-12-17: Implemented in CP-0159. The release is a separate step after the merge.

## Context

`unlisted-style-value` checks a configured style property against an allow list.
[ADR 0020](0020-read-style-values-in-calls-shared-styles-and-props.md) says that a `var(--name)` without a fallback is
reported, unless it is on the list. This record replaces that part.

A component library can set a variable for each size and read it in one place:

```clojure
(defclass tag-small []
  {"--tag-radius" app.tokens/radius-4})

(defclass tag-large []
  {"--tag-radius" "5px"})

(defclass tag-base []
  {:border-radius "var(--tag-radius)"})
```

The config then needs `"var(--tag-radius)"` on the list. The list grows with each variable, and the entry hides the raw
`"5px"`.

The question is how to check such a value without an entry for each variable.

## Decision

**Follow the variable.** When a configured property reads `var(--name)`, the rule checks every value that the files of
the run give to `--name`. It uses the list of the property that reads the variable.

- A variable can be set in a Spade declaration, in a `def` or in a `:style` prop, with the forms of ADR 0020. A `def`
  counts also when no style uses it.
- The files of all source directories of the run count together.
- The finding is at the place that sets the variable, once. Its property in the baseline identity is the variable.
- A value can read another variable. The rule follows it too, and stops at a variable that it already followed.
- A value that the rule cannot read, such as a local or a call, is left alone. The variable still counts as set.
- A variable without a fallback that no file sets is reported where the property reads it.
- A fallback is checked as before. The rule follows the variable also when the fallback is on the list.
- The list can still name `"var(--name)"`. Then the rule does not follow it.

CSS scope does not count: the rule checks all values of the variable, also when one of them cannot reach the property.

**Follow another name for a token.** A token that is not on the list passes when its `def` is only another name for a
token on the list, such as `(def tag-radius app.tokens/radius-4)`, directly or through other such names. A `def` of a
raw value does not make it pass, and neither does a token that is not on the list.

## Options

### Follow the variable to each value (chosen)

- Good, because the list holds only the allowed values.
- Good, because a raw value is reported at the place to fix.
- Bad, because a project that already uses the rule can get new findings after the upgrade.
- Bad, because a run on a part of a project can miss the place that sets a variable. Then the rule reports the variable,
  and the config needs an entry.

### Allow variables by a pattern (rejected)

Rejected because a pattern such as `var(--tag-*)` accepts each variable without a look at its value.

### Work out which value reaches the property (rejected)

Rejected because the rule must then know which element has which class. A wrong guess hides a raw value.

### Check the raw value of a token's `def` (rejected)

Rejected because a token of another family can have an allowed value. `(def line-width "0")` is not an opacity. When the
value is not allowed, the finding would be at the token and not at its wrong use.

## Consequences

- A config can drop its `"var(--name)"` entries for variables that its own files set.
- A project that uses the rule can need a baseline refresh after the upgrade. The release notes must say so.
- A variable that only JavaScript or a CSS file sets needs a fallback or an entry.

## Confirmation

- A test for a variable set in a declaration, a branch, a `def`, a `:style` prop and another file.
- A test for a chain, a cycle, an unset variable, a local value, an unknown call, and an entry for the variable.
- A test for a fallback with a raw value beside it.
- A test for a token that names a listed token, a raw value and another token, and for a cycle.
- The examples of the rule doc run as tests.

## Implementation

1. The rule, the tests and the rule doc.
2. A release.

## Revisit when

- A report shows a variable whose value cannot reach the property that reads it.
- A project needs more than 5 entries for variables that its own files do not set.

## More Information

- [ADR 0019](0019-allow-listed-values-for-style-properties.md)
- [ADR 0020](0020-read-style-values-in-calls-shared-styles-and-props.md)
- [`docs/rules/style-values.md`](../rules/style-values.md)
