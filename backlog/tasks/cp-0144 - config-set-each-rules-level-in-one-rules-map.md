---
id: CP-0144
title: "config: set each rule's level in one :rules map, with a fail level"
status: Done
assignee: []
created_date: "2026-12-11T13:00:00Z"
labels:
  - config
dependencies: []
priority: medium
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

What a rule does depends on its group's check, its tier, `--fail-on`, and whether the run compares against a baseline.
To run one rule of a group, a config must list every other rule of the group in `:disabled-rules`, and a rule that a
later release adds to the group is on.

### Fix

Implement [ADR 0018](../../docs/adr/0018-set-each-rules-level-in-one-map.md): each rule has one level, a `:rules` map
sets levels for a rule, a group or a tier, and `:fail-level` decides which levels fail the run.

```clojure
{:rules {:tier/bugs :error
         :idioms/* :off
         :idioms/cond-else-nil :error}
 :fail-level :warning}
```

- Levels `:off`, `:info`, `:warning` and `:error`. A finding fails the run when its level is at or above the fail level;
  with `--baseline`, only a new finding can fail it.
- Without `:fail-level`, a plain run uses `:error` and a baseline run uses `:info`, so both keep today's results.
- A rule key wins over a group key (`:idioms/*`), which wins over a tier key (`:tier/bugs`), which wins over the rule's
  default level.
- Default levels keep today's plain run: `:error` for the rules each group's check names today, `:warning` for the other
  rules with a tier, `:info` for `dynamic-sites`.
- Baseline writes keep every finding that is not `:off`. `--strict-baseline` fails on fixed entries of rules that run
  and are not `:off`, whatever the fail level.
- A finding that fails the run is labeled `error` and counts as blocking in the EDN and HTML output; any other finding
  is labeled with its level and counts as a warning. With no new settings, the labels stay as today.
- Rule ids are unique across groups, enforced by a test over the real catalog. Bare keys resolve to qualified keys. A
  bare and qualified key for one rule, an unknown key, level or fail level are errors listing valid values. A key for a
  rule of a group that does not run is valid and has no effect.
- `--rules '{...}'` and `--fail-level` apply for one run: bare keys resolve first, a flag key replaces the config's
  value for the same key, and the most specific key still wins.
- `:fail-on`, `--fail-on`, `:disabled-rules` and `--disable-rules` are removed in 0.0.70. Each is an error naming its
  replacement, built from the supplied selection without run-specific defaults. Configs and CI commands using them must
  change in the same release.
- `--only` and `--disable` select groups as before. Reports and baseline entries keep the bare rule id.
- `--list-rules` and each rule page show the key, default level and current level.
- Change this repository's own CI command from `--fail-on` to `--rules`.
- Update the README, `docs/rules.md`, `docs/severity.md`, `docs/baseline.md` and the rule pages that use `--fail-on` or
  `:disabled-rules`. Fix `docs/severity.md`, which says `reagent` only reports: its check fails on `discarded-hiccup`.

Remove the deprecated documentation sections. Add a short "Changed in 0.0.70" note with old → new config forms in
`docs/severity.md`. Documentation examples apply the `:rules` policy of a `;; config` line; `:off` yields no findings.

### Tests

Keep the default-behavior table for plain, baseline and strict-baseline runs and the independent baseline snapshot. One
`deftest` per case in the ADR's Confirmation section. The docs and README examples are covered by the docs examples
test.

<!-- SECTION:DESCRIPTION:END -->

## Acceptance Criteria

<!-- AC:BEGIN -->

- [x] #1 Every rule declares a valid default that reproduces its group's previous check.
- [x] #2 Rule, group, tier and unique bare keys resolve with the specified precedence and flag merge.
- [x] #3 Fail levels control labels, counts and exit status; baseline writes and strict scope follow levels.
- [x] #4 Removed keys and flags fail with replacement errors; invalid values fail clearly.
- [x] #5 Listings and rule pages show levels; documentation examples run as tests.
- [x] #6 Repository CI uses an equivalent `--rules` command; required checks and mutation passes are recorded.

<!-- AC:END -->

## Definition of Done

<!-- DOD:BEGIN -->

- [ ] #1 After merge, delete the branch locally and on GitHub, and remove its worktree when the work used one

<!-- DOD:END -->
