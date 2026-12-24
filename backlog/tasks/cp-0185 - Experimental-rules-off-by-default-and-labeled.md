---
id: CP-0185
title: "Experimental rules: off by default and labeled"
status: Done
assignee: []
created_date: "2026-12-24T16:00:00Z"
labels:
  - core
priority: medium
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

Some rule ideas need real code to settle their false-finding rate before they can be on for everyone. Today a rule is
either on at its default level or not shipped. There is no way to ship a rule that a project turns on to try it, and
that says plainly it may still change.

### Proposed

1. A group can mark a rule experimental. Its default level is `:off`, so it reports nothing until `:rules` sets a level,
   for example `{:docstrings/repeats-name-long :warning}`.
2. `--list-rules` shows `experimental` next to such a rule, and its docs heading carries an "Experimental" note that
   says the rule may change or be removed in any release.
3. A baseline write records an experimental rule's findings only when the rule is on, like any other rule.
4. An experimental rule graduates by changing its default level in a release, with a changelog line.

### Open questions

- Whether the severity model already allows a default level of `:off`, or needs a change. No rule uses it today.
- Whether a group wide `:<group>/*` level should turn experimental rules on. Proposed: no, they are turned on one by
  one.

### Fix

A group marks rules experimental through the optional `RuleExperimental` protocol. Such a rule defaults to `:off`, and
`group/validate-experimental` checks that only experimental rules default to `:off`. Only the rule's own key, bare or
qualified, sets its level: group and tier keys leave it off. `--list-rules` adds `[experimental]`, and docs/severity.md
describes the lifecycle. The note on the rule page, and the docs test for it, come with the first experimental rule.

<!-- SECTION:DESCRIPTION:END -->

## Definition of Done

<!-- DOD:BEGIN -->

- [x] An experimental rule reports nothing by default and reports at the level `:rules` sets.
- [x] `--list-rules` labels it experimental.
- [ ] Its rule page says so under its heading, with a docs test (with the first experimental rule).
- [x] A group default such as `:docstrings/*` does not turn it on.
- [x] docs/severity.md describes experimental rules.

<!-- DOD:END -->
