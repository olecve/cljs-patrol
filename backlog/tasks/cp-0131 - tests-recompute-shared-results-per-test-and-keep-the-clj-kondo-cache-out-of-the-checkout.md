---
id: CP-0131
title: "tests: recompute shared results per test, and keep the clj-kondo cache out of the checkout"
status: Idea
priority: low
labels: ["tests", "dev"]
created_date: "2026-12-08"
updated_date: ""
references: []
---

## Description

<!-- SECTION:DESCRIPTION:BEGIN -->

### Problem

A shuffled run of the whole suite with fixed seeds, and each test namespace alone in a fresh JVM, all passed: the tests
do not depend on each other's order. Two things still weaken mutation testing and hygiene:

- `integration/reg_fx_public_fn_test.clj` and `integration/literal_constant_assertion_test.clj` compute their results
  once in a top-level `delay` that several tests read, and `dev/java_io_check_test.clj` caches lint output the same way.
  After the unmutated run realizes the delay, a mutant in the code behind it is never executed again by those tests, so
  they cannot kill it.
- The `java-io-check` tests run clj-kondo with its disk cache on, and leave `.clj-kondo/.cache` in the checkout.

### Fix

Replace each shared `delay` with a function the tests call, or build the result in an `:each` fixture. Give the
clj-kondo calls in tests a temporary `:cache-dir`, or turn the cache off.

<!-- SECTION:DESCRIPTION:END -->
