---
id: CP-0181
title: Fail the run when a file cannot be read
status: To Do
assignee: []
created_date: "2026-12-24T09:00:00Z"
labels:
  - cli
priority: high
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

A file the reader cannot parse gives only a warning, and the run exits 0. In CI, the gate then stops checking the whole
file with no failure. One unusual token is enough, as in CP-0180.

```
WARN: could not parse test/a_test.clj : Invalid symbol: test/5.

✔ No problems
```

### Proposed

Count a file that cannot be read or parsed as a blocking problem: list it in the report and exit 1. Keep a way out for a
file the reader cannot handle yet, such as a config list of paths to skip, so a project can still run the gate while the
reader is fixed.

### Open questions

- Whether this is the default or a flag. Proposed: the default, since a silent skip makes a gate unsafe.
- Whether `--baseline` can absorb an unreadable file. Proposed: no, as a baseline entry is keyed by form text and the
  file has none.

<!-- SECTION:DESCRIPTION:END -->

## Definition of Done

<!-- DOD:BEGIN -->

- [ ] A run with an unreadable file exits 1 and names the file and the reason.
- [ ] A skipped path in the config is not read and does not fail the run.
- [ ] Docs and the changelog say how to skip a file.

<!-- DOD:END -->
