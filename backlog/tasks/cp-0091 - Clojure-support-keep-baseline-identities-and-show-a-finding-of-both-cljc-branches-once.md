---
id: CP-0091
title: "Clojure support: keep baseline identities and show a finding of both .cljc branches once"
status: Idea
labels: ["core", "clj"]
milestone: m-1
created_date: "2026-11-28"
updated_date: "2026-11-28"
references: []
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

Baseline identities (version 4) have no platform. When CP-0088 reads each `.cljc` branch for its own platform, a finding
in code outside any reader conditional holds for both platforms and could be reported twice. Adding the platform to the
identity would make every existing finding look new.

### Why

Users rely on their baseline. A tool update must not mark known findings as new, or fail `--strict-baseline` on findings
that only moved.

### Fix

Keep the version 4 identities. Report a finding that holds on both platforms once. If a later need appears to suppress a
finding on one platform only, add the platform in a new baseline version with a migration.

### Order

With or after CP-0088.

<!-- SECTION:DESCRIPTION:END -->
