---
id: CP-0181
title: Fail the run when a file cannot be read
status: Done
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

### Fix

A file that cannot be read or parsed fails the run in every mode. The run prints its findings, a totals line such as
`✖ 1 file could not be parsed`, and then lists each unreadable file with its reason on stderr, once, and exits 1. The
EDN reports carry `:unreadable-files`, and the baseline report gives `:exit-code 1`. A `--baseline` run counts none of
the baselined findings as fixed, since an unreadable file reports nothing. `--baseline-write` refuses and writes
nothing, as a baseline written then would miss the findings in those files.

There is no way to skip a file. A project fixes the file or waits for a reader fix. A skip list can come later if a
project needs one.

<!-- SECTION:DESCRIPTION:END -->

## Definition of Done

<!-- DOD:BEGIN -->

- [x] A run with an unreadable file exits 1 and names the file and the reason, in the standalone, baseline and
      baseline-write modes.
- [x] `--baseline-write` writes nothing when a file cannot be read.
- [x] The README says so.

<!-- DOD:END -->
