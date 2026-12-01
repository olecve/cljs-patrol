# ADR 0017: Tag Each Rule With The Platforms It Applies To

## Status

Proposed, 2026-12-01

## Context

cljs-patrol reads `.cljs` and `.cljc` files. With `--experimental-clj`, five groups also read `.clj` files:
`docstrings`, `tests`, `layout`, `idioms` and `comments`. The other ten groups read Hiccup, re-frame, Spade, CSS or the
DOM, and stay on ClojureScript.

Each group declares a default set of platforms (`:clj`, `:cljs`) since CP-0088. The ten UI groups declare `#{:cljs}`,
and the five language groups declare `#{:clj :cljs}`. In a `.cljc` file, the UI groups read the ClojureScript branch of
each reader conditional, and the language groups read the written source.

A platform set per group is not exact enough. The `tests` group holds six rules, and one of them does not hold on the
JVM: `js-hint-in-test` is about the `^js` hint, which only ClojureScript's externs inference reads.

`var-deref-in-test` flags `@#'my.app/private-fn`. That is valid syntax on both platforms, and many Clojure projects use
it to test a private function. The rule is about design, not syntax: the test reaches past the namespace's public API,
and that holds in Clojure as in ClojureScript.

The other 21 rules of the five language groups hold on `.clj` with no change to their logic: the 4 `docstrings` rules,
the 2 `layout` rules, the 8 `idioms` rules, the 2 `comments` rules, and 5 `tests` rules (`deftest-leading-article`,
`assertion-message-inline`, `conditional-assertion`, `literal-constant-assertion` and `var-deref-in-test`). All 104 rule
docs examples of the first 20 give their documented result when they are read as `.clj` files (a check made for this
record, with the examples written to `.clj` files in memory).

Users need a clear answer to "which rules check my `.clj` files". Without it, they cannot tell an intended finding from
a side effect of a rule written for ClojureScript.

## Decision

Give each rule a set of platforms. A rule has its group's set unless the group overrides it for that rule. A finding is
kept only on a file whose platform is in its rule's set.

- **Three kinds of groups.** A group is for ClojureScript (`#{:cljs}`), for Clojure (`#{:clj}`), or mixed
  (`#{:clj :cljs}`). Only a mixed group has overrides, and an override narrows a rule to one platform. An override that
  widens a rule, or repeats its group's set, is an error. The ten UI groups are for ClojureScript, the five language
  groups are mixed, and no group is for Clojure yet.
- **Override now.** `js-hint-in-test` is `#{:cljs}`. Its id and its ClojureScript behavior do not change.
- **Kept on both.** `var-deref-in-test` stays `#{:clj :cljs}`, because its reason holds in Clojure too. A project that
  accepts `@#'` in its tests can turn the rule off or keep the findings in its baseline.
- **The gate.** A finding is kept for a `.cljs` file when its rule has `:cljs`, for a `.clj` file when it has `:clj`,
  and for a `.cljc` file when it has either. One shared step drops the other findings, not each rule.
- **Validation.** Every rule with a tier has a platform set, and an override names a known rule and narrows its group's
  set.
- **Visible.** `--list-rules` and each rule page show the platforms of each rule.
- **Wording.** A message or hint that names ClojureScript, in a rule that also holds for Clojure, uses neutral words.
- **Unchanged.** Rule ids, tiers and baseline identities stay as they are. `--experimental-clj` stays until CP-0079.

## Options

### A platform set per group only (rejected)

- Good, because it is already in the code since CP-0088, and needs no change.
- Bad, because a group with mixed rules, such as `tests`, cannot say that one of its rules is ClojureScript-only.
- Bad, because that rule keeps reporting on `.clj` files, where its findings mean nothing.

### A platform set per rule, with group defaults (chosen)

- Good, because the group default covers most rules, and an override names only the exceptions.
- Good, because the catalog, `--list-rules` and the docs can show one exact answer per rule.
- Good, because a later rule, such as a Clojure-only one, needs only its own tag.
- Bad, because the gate drops findings after the rule ran, so a ClojureScript-only rule still spends time on `.clj`
  files. The overridden rule is cheap, so this costs little now.

### A platform set per rule, with no group default (rejected)

- Good, because every rule states its platforms where it is defined.
- Bad, because the ten UI groups would repeat `#{:cljs}` for each of their rules, and a new rule could forget it.
- Bad, because a group's purpose, such as Reagent or Spade, already says its platform once.

### Infer the platforms from what a rule reads (rejected)

Rejected because the code cannot tell the meaning of a rule from the forms it reads. A rule about ordinary maps can be
about CSS, and a rule about tests can depend on a ClojureScript-only hint.

## Consequences

A `.clj` file no longer gets `js-hint-in-test` findings. A baseline entry for one of those findings on a `.clj` file
becomes fixed, and `--strict-baseline` fails on it until the baseline is written again. This can only happen to users of
`--experimental-clj`.

`--list-rules` gets a platforms column. A script that reads its output may need a change.

The rule pages of the five language groups say which rules hold on `.clj`, with executable `.clj` examples (CP-0087).

## Confirmation

Before acceptance, confirm these results:

- Every rule with a tier has a platform set, and a test fails when an override names an unknown rule, widens its group's
  set or repeats it.
- `js-hint-in-test` reports on `.cljs` and `.cljc` files and not on `.clj` files.
- The other 21 language rules report on `.clj` files, and each has at least one executable `.clj` example or a test.
- A run on one or two open-source Clojure projects with `--experimental-clj` gives no finding that is false on JVM code,
  or each such finding has a task.
- Baseline identities are unchanged for every finding that stays.

## Implementation

1. Add the per-rule platform sets, the gate, the validation, the `--list-rules` column, the docs and the `.clj` examples
   (CP-0078).
2. Read cross-file evidence per platform (CP-0089), and report a finding of both `.cljc` branches once (CP-0091).
3. Drop "experimental" from the `.clj` flag (CP-0079).

## Revisit when

- A rule needs a platform that is not a file type, such as Babashka or ClojureCLR.
- The time ClojureScript-only rules spend on `.clj` files shows in `--timings` on a large Clojure project. Then skip
  them before they run, not after.
- A user needs to turn a rule off for one platform only. Then make the platform set configurable.

## More Information

- The group defaults and the `.cljc` views: CP-0088, [PR #196](https://github.com/olecve/cljs-patrol/pull/196), and
  `platforms` in [`group.clj`](../../src/cljs_patrol/group.clj).
- The tasks: CP-0077 (this record), CP-0078 (the implementation), CP-0079, CP-0089 and CP-0091 in milestone m-1 "Clojure
  support".
- How `.cljc` files are read: the "Reading `.cljc` files" section of [`docs/rules.md`](../rules.md).
- Executable docs examples per file type: [ADR 0004](0004-rule-docs-examples-are-tests.md) and CP-0087.
- A check on two open-source Clojure projects, on 2026-12-01: `clojure/tools.cli` and `ring-clojure/ring`, 16 source and
  test folders, read with `--experimental-clj --only docstrings,tests,layout,idioms,comments`. Main and the change give
  the same 115 findings: 88 `docstring-summary`, 13 `nested-call-chain`, 8 `assertion-message-inline`, 2
  `form-after-split-map`, 2 `conditional-assertion`, 1 `vec-of-map-filter` and 1
  `docstring-leading-trailing-whitespace`. None is false because the code is Clojure. These projects have no `^js` hint
  in their tests, so the gated rule found nothing to drop there. On invented samples, it gives 1 finding on `.cljs` and
  `.cljc` and 0 on `.clj`.
- The 2 `conditional-assertion` findings are guards on the environment, such as `(when (>= java-version 16) …)` and
  `(when *assert* …)`. The rule is right that they can skip assertions. Whether such guards should be left alone is a
  separate question, not a platform one.
