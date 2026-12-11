# CLAUDE.md

Guidance for AI assistants working on cljs-patrol.

## What This Tool Does

cljs-patrol is a standalone static analysis CLI for ClojureScript codebases. The rule groups are listed one line each in
the README's [Rule groups](README.md#rule-groups), and every rule is under [docs/rules/](docs/rules.md), one page per
group.

## Project Structure

```
src/cljs_patrol/
├── core.clj            # CLI entry point, argument parsing, group assembly
├── parser.clj          # AST walking, namespace resolution, file discovery
├── group.clj           # RuleGroup protocol every group implements
├── hiccup.clj          # Shared Hiccup-shape helpers (attrs, tags, result positions)
├── style_blocks.clj    # Shared reading of Spade/Garden selector blocks
├── baseline.clj        # Baseline identities, read/write, comparison
├── severity.clj        # Rule levels and tier classification
├── fs.clj              # File discovery and path helpers
├── timings.clj         # What --timings records and prints
├── groups/             # One namespace per rule group
│   ├── re_frame.clj    #   subs/events: unused, phantom, duplicate, effects
│   ├── spade.clj       #   styles: unused, defattrs-as-data, selector shapes
│   ├── reagent.clj     #   Hiccup shapes, inline components and handler logic, controlled inputs
│   ├── spade/          #   selector-shape helpers
│   ├── a11y.clj        #   accessibility on literal Hiccup vectors
│   ├── css_order.clj   #   CSS property order
│   ├── css_order/      #   the embedded stylelint order tables
│   ├── typography.clj  #   mixed Figma typography token groups
│   ├── tests.clj       #   conventions on test code
│   ├── layout.clj      #   what cljfmt's keypair split leaves behind
│   ├── idioms.clj      #   code a core idiom says more plainly
│   └── docstrings.clj  #   bbatsov docstring rules
└── reporters/          # console.clj, html.clj, edn.clj, markdown.clj
build.clj               # tools.build uberjar + native-image config
deps.edn                # Dependencies and aliases
docs/                   # Reference pages the README links to (see Documentation)
```

## Running the Tool

```bash
clojure -M:run <src-dir> [<src-dir> ...]        # analyze one or more directories
clojure -M:run --only re-frame <src-dir>         # only run re-frame checks
clojure -M:run --disable spade <src-dir>         # skip spade checks
clojure -M:run --output html <src-dir>           # write report.html
```

## Building

```bash
clojure -T:build uber                                    # produces target/cljs-patrol-dev.jar
clojure -J-Dcljs-patrol.version=0.2.0 -T:build uber      # produces target/cljs-patrol-0.2.0.jar
java -jar target/cljs-patrol-dev.jar <src-dir>
```

### Releasing

Push a version tag, and `.github/workflows/release.yml` does the rest: it runs the tests, builds the jar and the native
binaries with the version taken from the tag, creates the
[GitHub Release](https://github.com/olecve/cljs-patrol/releases) with them attached, and prepends the release notes to
`CHANGELOG.md` on `main`.

```bash
git tag v0.2.0
git push origin v0.2.0
```

## Testing

```bash
clojure -M:clj-kondo-deps:test          # run all tests
```

Tests live in `test/`, mirroring the `src/` structure. Fixture projects for the integration tests are in
`test-projects/<name>-app/`, outside `test/` because `test/` is a classpath root the runner scans: a fixture named
`*_test.clj` there would be loaded as a namespace, and several fixtures are malformed on purpose.

### Mutation testing

Every branch a change adds needs a test that fails when the branch breaks. The mutation runner
[mutacio-clj](https://github.com/olecve/mutacio-clj) checks that: it plants one small bug at a time in the code under
test and runs the tests that call that code. The `:mutate` alias in `deps.edn` gets it as a git dependency.

Run it in two steps:

```bash
# 1. While iterating: the changed definitions, with the namespace's own tests only. Seconds.
clojure -M:clj-kondo-deps:test:mutate cljs-patrol.groups.reagent -d changed-fn -t cljs-patrol.groups.reagent-test

# 2. Once, for the definitions that survived step 1: the same with every test. A few minutes.
clojure -M:clj-kondo-deps:test:mutate cljs-patrol.groups.reagent -d changed-fn
```

Step 2 matters because a test in another namespace, often an integration test, may kill a mutant that the own tests
miss. A mutant that step 2 kills but step 1 does not needs a test in the namespace's own test file, or a reason why not.
`-s main` in place of `-d` takes every line the branch changed.

With no `-t`, the runner loads every test namespace under `test/`; some need clj-kondo, hence `:clj-kondo-deps`. A rerun
with no changed file reuses the stored baseline. Run with `--fresh` after a change it cannot see: the JDK, JVM
properties, environment variables or files the tests read. [`docs/mutation-testing.md`](docs/mutation-testing.md) links
to the runner's guide and reference.

While iterating on a change, add `--iterate`: it reuses earlier outcomes. A plain run tests every mutant again after any
file change. `--iterate` trusts a kill even after the test that made it changed, so run once without it before a commit.
Check each timed-out mutant by hand: the runner counts a timeout as a kill, and a busy machine makes timeouts more
likely.

### Heavy checks

The full test suite, mutation runs, comparisons against `main` on fixture or real projects, and timing runs each keep
several cores busy for minutes. Several agents often share one machine, so:

- Run one heavy check at a time, across all sessions and agents. Check `ps` for running test or mutation JVMs before you
  start one, and wait for them. Nothing enforces this; it is an agreement.
- Run heavy JVM jobs under `nice -n 10`, so interactive sessions keep the CPU.
- Start with the narrowest check: the changed namespaces with `-s`, or one test namespace with `-n`. Widen to the full
  suite before a commit. A narrow run saves little when a namespace's own tests are end-to-end, and a kill in a narrow
  run is not always a kill in the full run, since test order and shared state can differ.
- Never stop a process that another session started.
- Measure timings only on a quiet machine.
- A brief for a coding agent states the same rules and the order of its checks.

## Linting

```bash
clojure -M:clj-kondo-deps:clj-kondo --lint src test dev build.clj
clojure -M:clj-kondo-deps:java-io-check src     # no java.io file access in src/ (ADR 0013)
```

`test-projects/` is not linted: those fixtures are malformed on purpose.

## Formatting

```bash
clojure -M:cljfmt fix src/ test/ dev/
```

Max line width: **129 characters**. Format before marking work complete.

Markdown is formatted separately, by prettier:

```bash
npm ci          # once
npm run format  # rewrite, or `npm run format:check` to verify
```

Prose wraps at **120 characters** (`.prettierrc.json`). `CHANGELOG.md` is excluded because the release workflow prepends
to it on every tag, and `test-projects/` because the Clojure linters skip it too.

## Documentation

The README is for someone who has not decided to use the tool yet: what it is, how to install and run it, the rule
groups one line each, and the config file. It is kept short on purpose — it was 671 lines before the reference moved
out, and the failure mode is appending to it until nobody reads it.

Everything that a reader consults **after** deciding lives under `docs/`:

| Page                    | Holds                                                                                   |
| ----------------------- | --------------------------------------------------------------------------------------- |
| `docs/rules.md`         | The index of rule groups, and reading `.clj` under `--experimental-clj`                 |
| `docs/rules/<group>.md` | What every rule in the group flags, what it leaves alone, and the group's configuration |
| `docs/baseline.md`      | Snapshotting an existing codebase and blocking only what is new                         |
| `docs/severity.md`      | Rule levels, fail level and tiers                                                       |

So when a change needs documenting:

- **A new rule, or a change to what one flags** — its group's page, `docs/rules/<group>.md`. A new group gets a new
  page, a line in the `docs/rules.md` index, and one line in the README's rule-group list.
- **A new flag** — the page for the feature it belongs to; the README only if it is one a first-time reader needs.
- **A new config key** — the example in the README's Configuration file section, and the page that explains it.

Every rule's section in `docs/rules/` leads with code, not prose, in this order: a key line,
`` `rule-key` · tier — Summary. `` (with ``· config [`:option`](#anchor)`` before the dash when a setting changes the
rule); a block with a `;; flagged` part and a `;; fix` part; a `**Left alone:**` block where the edges need showing;
and, when the summary is not enough, the full explanation folded into `<details>`. `docs_examples_test.clj` splits each
block into examples: a `;;` comment opening a line starts one, `;; flagged` and `;; fix` included, which runs to the
next such comment, blank lines and all, and an example with no opening comment ends at a blank line. Label an example of
several forms with a comment above its first form, never between its forms, and put a blank line before a form that uses
a name defined above it. A part of an example after a blank line must use a name an earlier part defines, so an
unlabeled example cannot slip into the one above it. Every other `clojure` or `edn` block in `docs/rules.md`,
`docs/rules/*.md` and `README.md` runs too. A config block must pass the config checks. Any other block holds labeled
examples: its first label starts with `flagged`, `left alone` or `fix`, and a later label that starts with none of them
keeps the expectation of the example before it. A `;; config {…}` line gives a block the config its examples need.
[ADR 0004](docs/adr/0004-rule-docs-examples-are-tests.md) records why and lists the failure messages with their fixes.
The test runs each example through the rule as a file of its own: a flagged example must be reported, a fix or
left-alone one must not, every chunk must parse, every rule the group declares needs a section, and every key-line link
must hit a heading. A fix is only checked against its own rule, so it may still trip a sibling rule if copied as is. A
rule PR leads with the same kind of examples.

Add `clj`, `cljs` or `cljc` after the fence language to choose the example's file type, such as ` ```clojure clj `.
Without a file type, examples run as `.cljs`. The file type applies to every example in the block; labels and
`;; config` lines work as before. A `clj` block enables `--experimental-clj` reading and runs only the page's groups
that read `.clj`. If none do, the test fails with the page name and example code. A `cljc` block runs as `.cljc`, so
groups with `platforms #{:cljs}` read only its `:cljs` branch. Keep the language as `clojure` for examples and `edn` for
config blocks.

Two things that keep the split honest: every page links back to the README, and a cross-reference between pages is a
relative link with an anchor (`[Property-order tables](rules/css-order.md#property-order-tables)`), never a bare
`#anchor`, which silently resolves to the wrong page.

## Docstrings

The `docstrings` group in this tool enforces the
[bbatsov clojure-style-guide](https://github.com/bbatsov/clojure-style-guide) docstring rules, and our own `.clj`
sources follow them too:

- **Summary line** must be a self-contained sentence ending in `.`, `!`, `?`, or `:` (colon is fine when it introduces
  an indented list/example). Put any additional prose on the next line, not as a continuation of the summary.
- **Continuation lines** in a multi-line docstring must be indented at least to the column of the opening quote.
- **No leading or trailing whitespace** inside the docstring.
- **A body of more than one sentence starts after a blank line.** A single sentence continuing the summary may sit
  directly beneath it; once there are two, the blank line is what keeps the summary readable as a summary.

Beyond style: **prefer no docstring over a redundant one**. If a well-named function's contract is already clear from
the name and signature, skip the docstring — `:missing-docstring` is not enabled, so nothing will ask you for one, and
the params then go inline with the name. Only write one when the docstring conveys something the reader can't derive: a
non-obvious return contract (e.g. "returns nil vs. empty set has different meaning"), a hidden invariant, an enumerated
shape, or the reason a conservative choice was made. Restating the name in prose is noise, and so is describing another
var — "Wraps `severity/count-by-level`" tells the reader to go and read something else.

The first three are machine-checked: CI runs the tool on its own sources under `--experimental-clj`, in the "Patrol our
own sources" step of `.github/workflows/test.yml`. Copy the command from there to run it locally.

## Backlog

Tasks live in `backlog/tasks/`, one markdown file per task, in the layout of Backlog.md 1.55.3:
`cp-<NNNN> - <Title>.md`, with four-digit, zero-padded IDs such as `CP-0001`. The number stays the same for the life of
a task.

- Edit the files directly. A new task takes the next free number, padded to four digits, and the same front matter:
  `id`, `title`, `status` (Idea, Next, Review or Done), `labels`, and `priority` only when it is high.
- Put the body inside the Description markers (`<!-- SECTION:DESCRIPTION:BEGIN -->` and `END`), with the sections
  Problem, Why, Flagged, Fix, Left alone, Notes and Links, so `backlog task view` and `backlog search` show it.
- Backlog.md is a viewer only: `backlog task list`, `backlog board`, `backlog search` and the read-only pages of
  `backlog browser`. Do not use `task create`, `task edit`, a save or a drag in the browser, `board export`, or `init`:
  they rewrite files.
- Do not create Backlog.md decisions or docs. Decisions are ADRs in `docs/adr/`. A task links its ADR in a Links
  section.
- `backlog/` is public. A task in it is about cljs-patrol only. It names no project that uses cljs-patrol, and it gives
  no detail that points to one: no product, screen, component, ticket, pull request, person, path, link, token name or
  exact count from that project. Write such a fact in neutral words, for example "a real codebase" or "a button with an
  icon".
- Private work never goes into this repository, not even as an ignored folder. That includes the clean-ups and
  priorities of a project that uses cljs-patrol: they are tracked elsewhere.
- CI fails when a file in `backlog/` holds a name from a private list. The list catches names, not clues, so a clue is
  the author's and the reviewer's job.

## Adding a New Rule Group

Each group is a record implementing the `RuleGroup` protocol in `group.clj`: `group-id`, `group-name`, `parse-handlers`,
`analyze`, `summary-lines`, `failed?`, `suggestions`, `rule->tier`, `default-levels`, `platforms` and `file-extensions`.
A group is for ClojureScript (`#{:cljs}`), for Clojure (`#{:clj}`), or mixed (`#{:clj :cljs}`). Only a mixed group may
implement `RulePlatforms` to narrow individual rules with `rule-platforms`; an override must be a smaller set than the
group's, and `group/validate-platforms` rejects any other. Otherwise every rule inherits the group default. A group with
config takes it through a `make-group` fn; see `layout.clj` for a small one.

Register the group in `assemble-groups` in `core.clj`. Rule ids must be unique across groups, including rules with no
tier; the real catalog test enforces this. Then, for every rule it adds:

- give it an explicit default in `default-levels`, a tier in `rule->tier` and list it under that tier in
  `docs/severity.md`
- give it a baseline identity in one of the rule sets at the top of `baseline.clj`; `baseline_test.clj` fails for a rule
  that has none
- if it holds on `.clj`, add it to the `--rules` map of the "Patrol our own sources" step in `test.yml`, or it will not
  gate
- document it on its group's page under `docs/rules/`, examples first (see Documentation); a new group gets a new page,
  a line in the `docs/rules.md` index, and one line in the README's rule-group list

## Key Architectural Notes

- **Parse phase:** `parser/analyze-project` walks every file an enabled group reads (`.cljs`/`.cljc`, and `.clj` under
  `--experimental-clj`), calls each group's `:parse` handlers per node type (list, vector, token), and accumulates
  results per file. Each group declares the file extensions it applies to via `file-extensions`; only matching groups
  are invoked per file. In `.cljc` files, groups with `platforms` equal to `#{:cljs}` read one projected ClojureScript
  view, including its namespace aliases. The language groups read the written source. Files are walked in parallel
  (`--jobs`), each on one thread, and their results merged in file order. A handler that keeps state about the file it
  reads puts it in `parser/file-state` or `parser/*file-memo*`, which the walker binds afresh per view, never in a
  namespace-level atom another thread's file would share.
- **Analyze phase:** Each group cross-references declarations vs. usages to compute unused/phantom sets.
- **Namespace resolution:** `parser/resolve-kw` handles `::alias/name`, `::local`, and `:plain` keywords using per-file
  alias maps extracted from `ns` forms.
- **Dynamic sites:** Dispatch/subscribe calls with non-literal keywords have no tier and default to `:info` for manual
  review. They block when their current level meets the fail level. In baseline comparisons, only new findings can
  block, including at the default `:info` fail level.
- **VS Code links:** Both console and HTML reports include `vscode://file/<abs-path>:<line>` links for one-click
  navigation.
