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
- Console output labels blocking findings `error` and others `info` or `warning`, with separate totals. Present baseline
  findings are labeled `baseline` and counted separately. Refused baseline writes label and count all added findings as
  errors, regardless of level and fail level.
- EDN adds no per-finding level label. `:blocking-count` counts blocking findings, and `:warning-count` counts all other
  reported findings, including info. Baseline counts cover only new findings.
- HTML adds no per-finding `info` or `warning` label. Sections containing blocking findings have a `BLOCKING` badge;
  section counts include all findings. Baseline badges require a new blocking finding. The baseline summary counts new
  blocking findings and warnings, with nonblocking info included in warnings.
- Rule ids are unique across groups, enforced by a test over the real catalog. Bare keys resolve to qualified keys. A
  bare and qualified key for one rule, an unknown key, level or fail level are errors listing valid values. A key for a
  rule of a group that does not run is valid and has no effect.
- `--rules '{...}'` and `--fail-level` apply for one run: bare keys resolve first, a flag key replaces the config's
  value for the same key, and the most specific key still wins.
- `:fail-on`, `--fail-on`, `:disabled-rules` and `--disable-rules` are removed in 0.0.70. Each is an error naming the
  setting and replacement and pointing to `docs/severity.md#changed-in-0070`, with no computed config. Empty values and
  flags in `=` form also fail. Option parsing respects `--` and values consumed by other options. Configs and CI
  commands using removed settings must change in the same release.
- `--only` and `--disable` select groups as before. Reports and baseline entries keep the bare rule id.
- Each rule page shows the key and default level. `--list-rules` also shows the current level.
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
- [x] #4 Removed keys and flags fail with documentation pointers; invalid values fail clearly.
- [x] #5 Rule pages show keys and defaults; listings also show current levels; documentation examples run as tests.
- [x] #6 Repository CI uses an equivalent `--rules` command; required checks and mutation passes are recorded.

<!-- AC:END -->

## Definition of Done

<!-- DOD:BEGIN -->

- [ ] #1 After merge, delete the branch locally and on GitHub, and remove its worktree when the work used one

<!-- DOD:END -->
