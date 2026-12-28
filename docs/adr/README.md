# Architecture Decision Records

Each record states one decision, the options that were considered, and the condition to revisit it.

| ADR                                                                | Title                                                                          | Status                                 | Date       |
| ------------------------------------------------------------------ | ------------------------------------------------------------------------------ | -------------------------------------- | ---------- |
| [0001](0001-native-image-garbage-collector.md)                     | Build The Linux Native Binary With The G1 Garbage Collector                    | Rejected                               | 2026-11-12 |
| [0002](0002-per-file-result-cache.md)                              | Cache The Analysis Result Of Each File                                         | Proposed                               | 2026-11-12 |
| [0003](0003-tell-data-vectors-from-hiccup.md)                      | Tell Data Vectors From Hiccup                                                  | Accepted                               | 2026-11-15 |
| [0004](0004-rule-docs-examples-are-tests.md)                       | Run The Rule Docs Examples As Tests                                            | Accepted                               | 2026-11-16 |
| [0005](0005-mutation-testing-in-one-jvm.md)                        | Test The Tests By Mutation In One JVM                                          | Accepted, partially superseded by 0016 | 2026-11-21 |
| [0006](0006-mutation-test-which-code-the-runner-changes.md)        | Choose Which Code The Mutation Runner Changes                                  | Accepted                               | 2026-11-21 |
| [0007](0007-mutation-test-undo-apply-with-a-kept-copy.md)          | Undo An Applied Mutant With A Kept Copy, Not Git                               | Accepted                               | 2026-11-21 |
| [0008](0008-mutation-test-report-in-plain-words.md)                | Show The Mutation Report In Plain Words On A Page Of Its Own                   | Accepted                               | 2026-11-21 |
| [0009](0009-mutation-test-replace-a-body-with-nil.md)              | Replace A Function Body With Nil As A Mutant                                   | Accepted                               | 2026-11-21 |
| [0010](0010-mutation-test-cache-and-resume.md)                     | Keep The Results Of A Mutation Run To Resume And Iterate                       | Accepted                               | 2026-11-21 |
| [0011](0011-mutation-test-stop-when-a-test-changes-a-file.md)      | Stop A Mutation Run When A Test Changes A File                                 | Accepted, partially superseded by 0012 | 2026-11-23 |
| [0012](0012-mutation-test-guard-skips-what-git-ignores.md)         | Skip What Git Ignores In The Mutation Test File Guard                          | Accepted                               | 2026-11-23 |
| [0013](0013-nio-paths-and-in-memory-test-file-system.md)           | Read And Write Files Through NIO Paths, And Test With An In-Memory File System | Accepted                               | 2026-11-23 |
| [0014](0014-flag-color-literals-outside-token-namespaces.md)       | Flag Color Literals Outside The Token Namespaces                               | Accepted                               | 2026-11-25 |
| [0015](0015-replace-prefer-tab-index-with-forbid-props-config.md)  | Replace Prefer Tab Index With Forbid Props Config                              | Accepted                               | 2026-11-26 |
| [0016](0016-extract-the-mutation-runner.md)                        | Move The Mutation Runner To A Project Of Its Own                               | Accepted                               | 2026-11-28 |
| [0017](0017-tag-each-rule-with-its-platforms.md)                   | Tag Each Rule With The Platforms It Applies To                                 | Accepted                               | 2026-12-01 |
| [0018](0018-set-each-rules-level-in-one-map.md)                    | Set Each Rule's Level In One Map                                               | Accepted                               | 2026-12-11 |
| [0019](0019-allow-listed-values-for-style-properties.md)           | Allow Only Listed Values For Configured Style Properties                       | Accepted, partially superseded by 0020 | 2026-12-15 |
| [0020](0020-read-style-values-in-calls-shared-styles-and-props.md) | Read Style Values In Calls, Shared Styles And Props                            | Accepted, partially superseded by 0021 | 2026-12-16 |
| [0021](0021-check-css-variables-where-they-are-set.md)             | Check CSS Variables Where They Are Set                                         | Accepted                               | 2026-12-17 |
| [0022](0022-property-based-tests-with-generated-code.md)           | Test Rules With Generated Code                                                 | Proposed                               | 2026-12-28 |

## Format

Each record has these sections, in this order. The sections in parentheses are optional.

1. **Status.** One line: the status and its date, such as `Proposed, 2026-11-13`. A later status keeps the first date in
   parentheses, such as `Rejected, 2026-11-12 (proposed 2026-11-12)`.
2. **(Outcome).** A dated addendum after a measurement or a change of status. The sections after it keep the proposal as
   it was. At acceptance, they can be aligned with the code, and the Outcome says so.
3. **Context.** The problem, and the facts that a reader can check.
4. **Decision.** One or two sentences that state the decision first. Then the parts of the decision.
5. **Options.** One `###` heading for each option, with its label in parentheses: chosen, rejected or deferred. An
   option with a real trade-off gets one flat list in the MADR style, with items such as `Good, because …` and
   `Bad, because …`. An option that is not possible, or that loses for one clear reason, gets one line: "Rejected
   because …".
6. **Consequences.** What changes, good and bad.
7. **Confirmation.** What must be true before the status changes to `Accepted`.
8. **(Implementation).** The steps, one pull request each.
9. **Revisit when.** The conditions that make the decision worth a new look. Each one is a fact that a reader can check.
10. **More Information.** Links to pull requests, commits, code and sources. A link to a page outside the repository is
    pinned to a tag or a commit. A link to a file in the repository is a relative link.

A record names no author. It is written in Simplified Technical English. A new record that replaces an old one says so
in its Context, and the old record gets the status `Superseded by ADR NNNN`. When it replaces only a part, the old
record keeps its status and adds `; partially superseded by ADR NNNN`.
