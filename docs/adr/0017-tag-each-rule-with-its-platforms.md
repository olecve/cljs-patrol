# ADR 0017: Tag Each Rule With The Platforms It Applies To

## Status

Accepted, 2026-12-01 (proposed 2026-12-01)

## Outcome

2026-12-01: the per-rule platform sets, the gate, the validation, the `--list-rules` column, the docs and the `.clj`
examples are in [PR #199](https://github.com/olecve/cljs-patrol/pull/199). Its Confirmation holds: validation rejects an
invalid group default and every invalid override, `js-hint-in-test` reports on `.cljs` and `.cljc` files and not on
`.clj` files, the other 21 language rules report on `.clj` files, and the two Clojure projects in More Information give
the same 115 findings before and after.

## Context

cljs-patrol reads `.cljs` and `.cljc` files. With `--experimental-clj`, five groups also read `.clj` files:
`docstrings`, `tests`, `layout`, `idioms` and `comments`. The other ten groups read Hiccup, re-frame, Spade, CSS or the
DOM, and stay on ClojureScript.

Since CP-0088, each group declares a set of platforms (`:clj`, `:cljs`). The ten UI groups declare `#{:cljs}`, and the
five language groups declare `#{:clj :cljs}`. In a `.cljc` file, the UI groups read the ClojureScript branch of each
reader conditional, and the language groups read the written source.

A platform set per group is not exact enough. One rule of the `tests` group does not hold on the JVM: `js-hint-in-test`
is about the `^js` hint, which only ClojureScript's externs inference reads.

`var-deref-in-test` flags `@#'my.app/private-fn`. That is valid syntax on both platforms, and many Clojure projects use
it to test a private function. The rule is about design, not syntax: the test reaches past the namespace's public API.
That holds in Clojure as in ClojureScript.

The other 21 rules of the five language groups hold on `.clj` with no change to their logic: the 4 `docstrings` rules,
the 2 `layout` rules, the 8 `idioms` rules, the 2 `comments` rules, and 5 `tests` rules. Leaving out `js-hint-in-test`
and `var-deref-in-test`, 20 of these rules have 107 primary docs examples, and all 107 give their documented result as
`.clj` files.

Users need a clear answer to "which rules check my `.clj` files". Without it, they cannot tell an intended finding from
a side effect of a rule written for ClojureScript.

## Decision

Each rule inherits its group's platforms unless an override narrows them. After analysis, keep a finding only when the
platforms of its file overlap the platforms of its rule.

- **Platforms.** A group declares a non-empty subset of `#{:clj :cljs}`, and each of its rules inherits it. An override
  names a known rule and gives a non-empty, smaller subset of the group's set.
- **Override now.** `js-hint-in-test` is `#{:cljs}`. Its id and its ClojureScript behavior do not change.
- **Var dereference.** `var-deref-in-test` applies to both platforms.
- **The gate.** A `.cljs` file has `:cljs`, a `.clj` file has `:clj`, and a `.cljc` file has both. One shared step after
  analysis drops a finding whose file and rule have no platform in common.
- **Limits.** Platform sets say where a rule applies. They do not select reader branches, and they do not keep evidence
  apart by platform. A rule that needs the forms or the evidence of one platform needs that from the reader, not from
  its tag. Source checks, such as layout and comments, keep reading the written file.
- **Validation.** Tests check every group's default, every rule's set, and every override.
- **Visible.** `--list-rules` and each rule page show the platforms of each rule.
- **Unchanged.** Rule ids, tiers and baseline identities stay as they are. `--experimental-clj` stays until CP-0079.

## Options

### Move `js-hint-in-test` to a ClojureScript-only group (rejected)

- Good, because platform sets stay a property of groups, with no overrides.
- Bad, because `--only tests` would no longer run this test rule, unless group selection also changes.
- Bad, because the next platform-specific test rule would need the same split.

### A platform set per rule, with group defaults (chosen)

- Good, because the group default covers most rules, and an override names only the exceptions.
- Good, because a Clojure-only rule in a mixed group can declare `#{:clj}`.
- Good, because the catalog, `--list-rules` and the docs can show one exact answer per rule.
- Bad, because the gate drops findings after the rule ran, so a ClojureScript-only rule still spends time on `.clj`
  files. The one overridden rule is cheap, so this costs little now.

### A platform set per rule, with no group default (rejected)

- Good, because every rule states its platforms explicitly.
- Good, because validation can reject a rule with no platform set.
- Bad, because every rule of a platform-specific group repeats the same set.

## Consequences

A `.clj` file no longer gets `js-hint-in-test` findings. A baseline entry for such a finding on a `.clj` file becomes
fixed, and `--strict-baseline` fails on it until the baseline is written again. This can only happen to users of
`--experimental-clj`.

A project that accepts `@#'` in its tests can keep those findings in its baseline, or disable the `tests` group.

`--list-rules` gets a platforms column. A script that reads its output may need a change.

## Confirmation

Before acceptance, confirm these results:

- Validation rejects an invalid group default, even when every rule has an override. It rejects an override that names
  an unknown rule, widens its group's set or repeats it.
- `js-hint-in-test` reports on `.cljs` and `.cljc` files and not on `.clj` files.
- The other 21 language rules report on `.clj` files, and each has at least one executable `.clj` example or a test.
- For each Clojure project checked, its commit, source paths, command and findings are recorded, and each finding that
  is false on JVM code has a task.
- Baseline identities are unchanged for every finding that stays.

## Implementation

1. Add the per-rule platform sets, the gate, the validation, the `--list-rules` column, the docs and the `.clj` examples
   (CP-0078).

## Revisit when

- A rule needs a runtime other than `:clj` and `:cljs`, such as Babashka or ClojureCLR.
- A profile shows at least 5% of the lint time spent on rules that read files on which they cannot report. Then skip
  those rules before they run, not after.
- A user asks to turn off one rule on one platform only.

## More Information

- The group defaults and the `.cljc` views: CP-0088, [PR #196](https://github.com/olecve/cljs-patrol/pull/196), and
  `platforms` in [`group.clj`](../../src/cljs_patrol/group.clj).
- Later work in milestone m-1 "Clojure support": CP-0089 keeps cross-file evidence apart per platform, CP-0091 reports a
  finding of both `.cljc` branches once, CP-0092 lets a namespace say which platform it is for, and CP-0079 drops
  "experimental" from the `.clj` flag.
- How `.cljc` files are read: the "Reading `.cljc` files" section of [`docs/rules.md`](../rules.md).
- Executable docs examples per file type: [ADR 0004](0004-rule-docs-examples-are-tests.md) and CP-0087.
- A check on two open-source Clojure projects, on 2026-12-01, with
  `clojure -M:run --experimental-clj --only docstrings,tests,layout,idioms,comments <paths>`:
  - `clojure/tools.cli` at `b581b69236cb`, paths `src/main` and `src/test`;
  - `ring-clojure/ring` at `5f745bbc7dae`, the `src` and `test` folders of `ring-bench`, `ring-core`,
    `ring-core-protocols`, `ring-devel`, `ring-jakarta-servlet`, `ring-jetty-adapter`, `ring-servlet` and
    `ring-websocket-protocols`.

  Main and this change give the same 115 findings: 88 `docstring-summary`, 13 `nested-call-chain`, 8
  `assertion-message-inline`, 2 `form-after-split-map`, 2 `conditional-assertion`, 1 `vec-of-map-filter` and 1
  `docstring-leading-trailing-whitespace`. None is false because the code is Clojure. These projects have no `^js` hint
  in their tests, so the gate found nothing to drop there. On invented samples, `js-hint-in-test` gives 1 finding on
  `.cljs` and `.cljc` and 0 on `.clj`.

- The 2 `conditional-assertion` findings are guards on the environment, such as `(when (>= java-version 16) …)` and
  `(when *assert* …)`. The rule is right that they can skip assertions. Whether such guards should be left alone is a
  separate question, not a platform one.
