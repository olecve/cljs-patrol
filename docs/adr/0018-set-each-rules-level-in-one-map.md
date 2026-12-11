# ADR 0018: Set Each Rule's Level In One Map

## Status

Accepted, 2026-12-11 (proposed 2026-12-11)

## Outcome

2026-12-11: Built explicit rule defaults, rule/group/tier level selection, fail levels, EDN flags, legacy-setting
translation with migration warnings, level-based reporting and baseline scope, and rule listings and documentation. The
repository's CI uses `--rules`. Tests cover the Confirmation cases and documentation examples. Compatibility keeps one
legacy label: with baseline fail-on, an unselected new dynamic site still prints `warning`; new settings print `info`
for that nonblocking level. Baseline identities and the format version stay unchanged. Deprecated fail-on resolves only
against enabled groups, including the empty-tier fallback to group checks. Migration warnings omit run-specific
defaults. Qualified rule identities stay independent internally while reports keep bare ids. Both configured and CLI
fail levels are validated; `--rules` accepts exactly one EDN map.

## Context

Three settings decide what a rule does today:

- `--only` and `--disable` select whole groups.
- `:disabled-rules` (`--disable-rules`) turns off single rules. Their findings are omitted from reports, counts,
  baseline writes and the exit status. The flag replaces the configured set.
- `:fail-on` (`--fail-on`) names the tiers (`bugs`, `deprecations`, `cleanup`), the rules, or `all` that block. The
  other findings are reported as warnings, and in a plain run the findings of the one rule with no tier,
  `dynamic-sites`, as info.

Without `--fail-on`, a plain run fails when a group's own check fails. Each check names the rules that block: for
example, the `spade` check names `unused-styles` and four selector rules, and the `idioms`, `tests` and `docstrings`
checks name none. `dynamic-sites` is reported as info and never fails a plain run. With `--baseline`, every new finding
fails, whatever its tier, and `--strict-baseline` also fails on every fixed entry of a rule that runs.

So what a rule does depends on four things: its group's check, its tier, `--fail-on`, and whether the run compares
against a baseline. A user cannot read a rule's behavior from the config.

To run one rule of a group, a config must name every other rule of that group:

```clojure
{:disabled-rules #{:bang-prefixed-binding
                   :into-empty
                   :negated-equality
                   :negated-test
                   :nested-call-chain
                   :plus-minus-one
                   :short-thread
                   :unconditional-cond-threading
                   :vec-of-map-filter}}
```

This list does not say its intent, which is "only `cond-else-nil`". When a release adds a rule to the group, the rule is
on, and a baseline write with `--allow-new` after the version bump takes its findings into the baseline.

The 77 rule ids are unique today, but an id is a bare keyword, such as `:cond-else-nil`, and does not say its group.
`:disabled-rules` and `:fail-on` also check ids in different ways: only `:disabled-rules` accepts a rule of a group that
does not run and lists the known ids in its error.

clj-kondo gives each rule one of the levels `:off`, `:info`, `:warning` and `:error`, and a separate `--fail-level`
decides which levels fail the run. It takes `warning` or `error`, and its default is `warning`, so an `:info` finding
never fails. ESLint gives each rule `off`, `warn` or `error`, and only `error` fails the run.

How should a config say, for each rule, whether it runs and whether it blocks?

## Decision

Each rule has one level, set in a `:rules` map for a rule, a group or a tier, and `:fail-level` decides which levels
fail the run. The settings `:fail-on`, `--fail-on`, `:disabled-rules` and `--disable-rules` are deprecated.

```clojure
{:rules {:tier/bugs :error
         :idioms/* :off
         :idioms/cond-else-nil :error}
 :fail-level :warning}
```

- **Levels.** `:off` omits the rule's findings from reports, counts, baseline writes and the exit status. `:info`,
  `:warning` and `:error` report a finding.
- **Fail level.** A finding fails the run when its level is at or above the fail level, in the order `:info`,
  `:warning`, `:error`. With `--baseline`, only a new finding can fail the run. Without `:fail-level`, a plain run uses
  `:error` and a baseline run uses `:info`, which keeps today's results for both. clj-kondo has no `:info` fail level:
  here it keeps a baseline run failing on every new finding.
- **Keys.** A rule key names the group and the rule, `:idioms/cond-else-nil`. A group key, `:idioms/*`, covers every
  rule of the group, including a rule that a later release adds. A tier key, `:tier/bugs`, `:tier/deprecations` or
  `:tier/cleanup`, covers every rule of the tier, including a later one. The `tier/` prefix keeps a tier key apart from
  a bare rule key and from a group key: a tier is not a namespace of rule keys, so `:bugs/*` would name keys that do not
  exist. `tier` is reserved, and no group can take that name. The most specific key wins: a rule key, then a group key,
  then a tier key, then the rule's default level.
- **Default levels.** Each rule has a default level that keeps today's plain run: `:error` for a rule that its group's
  check names today, `:warning` for the other rules with a tier, and `:info` for `dynamic-sites`. The rule docs and
  `--list-rules` show the default.
- **Baseline.** A baseline write keeps every finding that is not `:off`. `--strict-baseline` fails on a fixed entry of a
  rule that runs and is not `:off`, whatever its level and the fail level, as today.
- **Output.** A finding that fails the run is labeled `error` and counts in the EDN `:blocking-count` and the HTML
  blocking badge. Any other finding is labeled with its level, `info` or `warning`, and counts in `:warning-count`.
  These labels are the same as today's for every rule when no new setting is used.
- **Bare keys.** `:cond-else-nil` is valid while the id is unique, and resolves to its qualified key. If a later release
  adds a second rule with that id, the bare key is an error when the config loads. A bare key and a qualified key for
  the same rule in one map are an error.
- **Checks.** A key for a rule of a group that does not run is valid and has no effect. An unknown key, level or fail
  level is an error that lists the valid values.
- **Flags.** `--rules` takes an EDN map in the same form, such as `--rules '{:tier/cleanup :error}'`, and `--fail-level`
  takes a level. For one run, bare keys in both maps first resolve to their qualified keys. Then a flag key replaces the
  config's value for the same key, and the most specific key still wins. So `--rules '{:tier/cleanup :error}'` does not
  change a rule that the config covers with a rule key or a group key, such as `:idioms/* :off`. To change such a rule,
  the flag names the same key.
- **Deprecated settings.** Until their removal, they still work and print a warning that shows the new form.
  `:disabled-rules #{:x}` means `:off` for `x`. `:fail-on` means `:error` for the tiers and rules it names, `:warning`
  for every other rule with a tier, and `:fail-level :error`. `dynamic-sites` keeps its default. A rule in both
  `:disabled-rules` and `:fail-on` is `:off`, as today. An empty `:fail-on` or `--fail-on ""` is the same as no
  `:fail-on`, as today. A run that mixes a deprecated setting with `:rules`, `:fail-level`, `--rules` or `--fail-level`,
  in the config or as a flag, is an error.
- **Groups.** `--only` and `--disable` still select groups. A rule of a group that does not run gives no findings,
  whatever its level.
- **Unchanged.** Reports, the EDN findings and baseline entries keep the bare rule id, so no baseline needs a migration.
  The tiers stay: a tier says what kind of problem a rule finds, and a level says what the run does with it.

## Options

### Levels in one `:rules` map, with a fail level (chosen)

- Good, because one map answers "does this rule run", and one setting answers "which levels block".
- Good, because a group or tier key states the intent, and covers a rule that a later release adds too.
- Good, because the defaults keep today's results for a plain run and a baseline run, so no config has to change.
- Good, because the model is close to clj-kondo, which many Clojure users run. Only the `:info` fail level is new.
- Bad, because the fail level has a different default in a plain run and in a baseline run, and a reader must know it.
- Bad, because every config and CI command that uses a deprecated setting must change before the removal.

### Levels in one `:rules` map, and only `:error` fails (rejected)

- Good, because a level alone decides the exit status, as in ESLint.
- Bad, because a baseline run no longer fails on every new finding. To keep that, a project must raise every tier and
  `dynamic-sites` to `:error`, including the four `bugs` rules whose default is `:warning`.

### Levels with one fail level default for both kinds of run (rejected)

- Good, because the fail level means the same in every run, and a reader does not need to know the kind of run.
- Bad, because one of the two kinds of run changes its result. With a default of `:error`, a baseline run no longer
  fails on new warnings. With a default of `:info`, a plain run fails on every finding. Each change needs a migration of
  the configs and CI commands that use that kind of run.

### Keep `:fail-on` and `:disabled-rules`, and add group and tier keys to them (rejected)

- Good, because it is the smallest change that keeps a new rule of a turned-off group off, as in
  `{:disabled-rules #{:idioms/*}}`.
- Good, because existing configs and CI commands do not change.
- Bad, because whether a rule runs and whether it blocks stay two settings, and a rule's behavior still depends on its
  group's check and on the kind of run.

### Levels in `:rules`, with `:fail-on` and `:disabled-rules` kept as permanent aliases (rejected)

- Good, because no config has to change.
- Bad, because the same intent has two forms for good, and the docs, the errors and the tests must cover both. A run
  that mixes them must stay an error, because `--fail-on bugs` means "only bugs block" and a config key
  `:idioms/cond-else-nil :error` means "this rule blocks".

### clj-kondo's nested shape, `{:linters {:rule {:level :off}}}` (deferred)

- Good, because the value is a map, which leaves room for options of one rule.
- Bad, because options already live under group keys, such as `{:idioms {:min-calls 3}}`, so a rule's options would have
  two places.
- Bad, because no rule needs options of its own yet, so the extra nesting gives no benefit now.

### Keys qualified with the full namespace, `:cljs-patrol.idioms/cond-else-nil` (rejected)

Rejected because the keys get long on every line, and the short form, `::idioms/cond-else-nil`, does not exist in EDN:
`::` resolves only in Clojure code with a current namespace.

## Consequences

A config can say "only this rule of this group" in two lines, and a version bump does not turn on a new rule of a group
that the config turned off. A tier key keeps every rule of the tier at one level, including a new one.

With no `:rules` and no `:fail-level`, a plain run and a baseline run give the same exit status and labels as today. Two
outputs change, because the counts now follow the same rule as the exit status:

- Today a plain run with no `--fail-on` counts every finding as blocking in the EDN output, and shows no blocking badge
  in HTML. With levels, only the findings that fail the run count as blocking, and the badge shows them.
- Today a baseline run with no `--fail-on` shows no blocking badge and no "New: N blocking" line in HTML. With the
  `:info` fail level, every new finding fails the run, so both appear.

This repository's own CI command passes `--fail-on` with a list of rules, and changes to `--rules` in the same release.

The README, `docs/rules.md`, `docs/severity.md`, `docs/baseline.md` and each rule page show `:rules`, `:fail-level` and
the rule's default level, and replace the uses of `--fail-on` and `:disabled-rules` in their examples. The deprecated
settings move to a short section that a later release removes. `docs/severity.md` also stops saying that `reagent` only
reports: its check fails on `discarded-hiccup`.

## Confirmation

- Tests show the precedence: a rule key over a group key over a tier key over the default level, for each level.
- With no `:rules` and no `:fail-level`, a plain run and a baseline run give the same labels and exit status as today,
  for every rule.
- A finding fails the run exactly when its level is at or above the fail level, and under `--baseline` only when it is
  new. `--strict-baseline` fails on a fixed entry of a rule that runs and is not `:off`, and not on one that is `:off`
  or in a group that does not run.
- Bare keys resolve before the merge. A flag key replaces the config's value for the same key, and the most specific key
  wins after that: a flag tier key does not change a rule that a config group key covers.
- Each deprecated setting gives the levels described above and prints the warning. A rule in both `:disabled-rules` and
  `:fail-on` is `:off`. An empty `:fail-on` is the same as none. A run that mixes a deprecated setting with the new
  settings is an error.
- A bare key that names two rules, a bare key and a qualified key for one rule, an unknown key, an unknown level and an
  unknown fail level are errors that list the valid values.
- A finding that fails the run is labeled `error` and counts as blocking; any other finding is labeled `info` or
  `warning` and counts as a warning, in the console, EDN and HTML output.
- A baseline written for the same findings is the same before and after the change.
- `--list-rules` and the rule pages show each rule's key, default level and current level.
- The examples in the rule docs and the README run as tests, as ADR 0004 asks.

## Implementation

1. Give each rule its default level. Read and check `:rules`, `:fail-level`, `--rules` and `--fail-level`. Map the
   deprecated settings onto levels with a warning. Decide labels, counts, the exit status and baseline writes by level
   and fail level. Show levels in `--list-rules` and the rule pages. Change this repository's CI command to `--rules`.
   Update the README, `docs/rules.md`, `docs/severity.md`, `docs/baseline.md` and the rule pages
   ([CP-0144](../../backlog/tasks/cp-0144%20-%20config-set-each-rules-level-in-one-rules-map.md)).
2. In a later release, after the release notes said so, remove the deprecated settings.

## Revisit when

- A rule needs options of its own that do not fit under its group key. The level then becomes a map, `{:level :error}`.
- Two groups need the same rule id, so a bare key can no longer name one rule.
- Users ask for levels per path, as ESLint's `files` entries give.
- Users ask to fail a run on a number of warnings, as ESLint's `--max-warnings` does.

## More Information

- [Severity tiers](../severity.md): tiers, `--fail-on` and the exit status today.
- [Rule selection](../rules.md#rule-selection): `--only`, `--disable` and `:disabled-rules` today.
- [`src/cljs_patrol/severity.clj`](../../src/cljs_patrol/severity.clj): `parse-fail-on`, `count-by-fail-on` and the tier
  helpers.
- [`src/cljs_patrol/core.clj`](../../src/cljs_patrol/core.clj): `standalone-failed?`, `baseline-failed?`,
  `standalone-severity` and the `:disabled-rules` check.
- [ADR 0017](0017-tag-each-rule-with-its-platforms.md): the same pattern of a group default with a rule override, for
  platforms.
- [ADR 0004](0004-rule-docs-examples-are-tests.md): the docs examples run as tests.
- [clj-kondo configuration](https://github.com/clj-kondo/clj-kondo/blob/v2026.12.07/doc/config.md): levels in a
  `:linters` map.
- [clj-kondo exit codes](https://github.com/clj-kondo/clj-kondo/blob/v2026.12.07/README.md#exit-codes): `--fail-level`
  takes `warning` or `error`, and defaults to `warning`.
- [ESLint rules configuration](https://github.com/eslint/eslint/blob/v10.16.0/docs/src/use/configure/rules.md): `off`,
  `warn` and `error` per rule.
