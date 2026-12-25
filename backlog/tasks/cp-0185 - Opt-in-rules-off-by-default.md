---
id: CP-0185
title: "Opt-in rules: off by default"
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

Some rules should not be on for everyone: a newer form a project may choose not to adopt, or a rule whose false-finding
rate still needs real code to settle. Today a rule is either on at its default level or not shipped.

### Proposed

A rule may default to `:off`. It reports nothing until `:rules` turns it on, and its rule page says why it is opt-in.

### Fix

A group's `default-levels` may give a rule `:off`. Only the rule's own key, bare or qualified, turns it on: a group or
tier key leaves it off, so a release that adds an opt-in rule changes nothing until a project names it. docs/severity.md
describes opt-in rules, and a docs test checks that each opt-in rule's page starts with an **Opt-in.** note and that no
other rule's page has one. An earlier draft added separate "experimental" rules that only their own key could turn on;
it was dropped as more machinery than the rules need.

<!-- SECTION:DESCRIPTION:END -->

## Definition of Done

<!-- DOD:BEGIN -->

- [x] An opt-in rule reports nothing by default and reports at the level `:rules` sets.
- [x] Left off, it writes nothing to the baseline and never blocks.
- [x] A group key such as `:reagent/*` or a tier key leaves it off.
- [x] Its rule page says why it is opt-in, right under the key line, checked by a docs test.
- [x] docs/severity.md describes opt-in rules.

<!-- DOD:END -->
