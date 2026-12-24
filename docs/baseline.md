# Baseline

Adopting cljs-patrol on a codebase that already has findings: snapshot what is there, then block only what is new.

[← back to the README](../README.md)

Existing codebases often have many issues. The baseline feature lets you snapshot current issues so CI only fails on
**new** ones.

## Setup

1. Run analysis and write the baseline:

```bash
clojure -M:run --baseline-write src/cljs/myapp
```

This creates `src/cljs/myapp/.cljs-patrol/baseline.edn` with all current issues. The baseline file is placed inside the
source directory by default. Commit this file.

2. Use `--baseline` in CI:

```bash
clojure -M:run --baseline src/cljs/myapp
```

Exits `0` if every found issue is in the baseline. Exits `1` only on **new** issues.

## Why baselines survive refactors and reformats

Every issue but two is identified by what it is, never by its line: a re-frame issue by its fully-qualified keyword; a
style, typography or docstring issue by its namespace and var; a test name by the var it names; and a Hiccup, test-code
or layout issue by its file and its source text with whitespace collapsed. Moving code, renaming a file that holds a
registration, or running `cljfmt` leaves the baseline as it is, while an offending form with different source text still
counts as new. The two exceptions are a deprecated effect and a dynamic dispatch or subscribe site, identified by their
file and line: a line added above one makes it count as new.

`bang-prefixed-binding` uses the rule, file, enclosing top-level name (`:test`), binding name (`:kind`) and the binding
at fault (`:form`). A plain binding stores its name and initializer, such as `!open (atom false)`; a parameter or
destructuring entry stores only that entry, such as `!source`. Whitespace is normalized as for other forms. Edits to the
body or other bindings keep the identity. Two bindings with the same name in one definition stay distinct when their
initializers differ. A binding read in both platform views uses the first view (Clojure before ClojureScript) for its
identity, even when the other view supplies the rename hint.

A `letfn` function name stores its small declaration: the name, parameter vectors and body, without the outer
parentheses. This keeps functions with the same name and parameters but different bodies distinct.

Baselines written by 0.0.67 or earlier store the whole form for this rule. These entries match current findings by rule,
file, top-level name and binding name. Exact baseline matches take priority. For each remaining migration key, read the
old forms' binding sites and count their distinct short forms. One old form can cover several distinct bindings; several
old forms representing the same short binding share one slot. Current findings that match these reconstructed forms take
priority, then remaining findings fill remaining slots in normalized form text order. An unfilled slot reports its old
entries as fixed; current findings beyond that capacity are new. Thus unchanged source produces neither new nor fixed
findings, even when deduplication changes the count. The next `--baseline-write` replaces the whole forms with short
binding forms without `--allow-new`. This migration does not change identities for other rules or the baseline format
version.

A baseline written by an older release can carry an older format version. The tool then stops with an error asking you
to run `--baseline-write --allow-new` once.

## Rewriting the baseline

Once a baseline exists, `--baseline-write` only shrinks it. A write that would add a finding the baseline lacks is
refused: the file is left as it was, the findings are listed, and the run exits `1`.

```bash
clojure -M:run --baseline-write src/cljs/myapp   # a finding was fixed: written, the baseline loses its entry
clojure -M:run --baseline-write src/cljs/myapp   # a finding was added: refused, nothing written
```

```
src/cljs/myapp/settings.cljs
  12  error  [:textarea {:on-change on-change}]  missing-accessible-name

✖ 1 problem (1 error, 0 warnings)

Rule docs:
  missing-accessible-name  https://github.com/olecve/cljs-patrol/blob/main/docs/rules/a11y.md#missing-accessible-name

Refusing to write src/cljs/myapp/.cljs-patrol/baseline.edn: the findings above are not in it. Fix them, or pass --allow-new to add them.
```

Pass `--allow-new` when the additions are meant, as after upgrading cljs-patrol, changing `.cljs-patrol/config.edn`, or
moving a deprecated effect or dynamic site to another line:

```bash
clojure -M:run --baseline-write --allow-new src/cljs/myapp
```

<details>
<summary>Why a write is refused</summary>

`--baseline` blocks a new finding; rewriting the baseline is how a finding stops counting as new. Without the guard,
fixing a red CI run and accepting the bug that turned it red are the same command. With it, accepting is a separate flag
that shows up in the command and in review.

The first write, with no baseline file yet, needs no flag. A baseline that cannot be compared, an older format version
or a file that does not parse, stops the write with the read error unless `--allow-new` is passed. `--allow-new` without
`--baseline-write` is an error.

A write records only enabled rules in the groups it runs. Use the same `--only`, `--disable` and
[`:rules`](rules.md#rule-selection) settings as the `--baseline` check. A narrower write drops the excluded entries, and
a later write that enables them again needs `--allow-new` to put them back.

</details>

## Output with baseline

Entries for disabled rules and groups that did not run are outside the comparison scope: they count as neither new,
present nor fixed, and cannot fail `--strict-baseline`. Set a rule to `:off` in `:rules` or `--rules` to exclude it.

Set levels with `:rules`; `:fail-level` defaults to `:info` in a baseline run, so every new finding blocks. Console
output labels a blocking new issue `error`, a nonblocking one with its level, and a baselined one `baseline`.
`--quiet-baseline` leaves the baselined ones out. The totals count new issues, then the baseline:

```
src/app/subs.cljs
   5  error     :app.subs/users  duplicate-subs
  12  baseline  :app.subs/old    unused-subs

✖ 1 problem (1 error, 0 warnings) · 8 in baseline, 3 fixed
3 baseline issues no longer present. Run --baseline-write to refresh the baseline.
```

A file that cannot be parsed fails the run. It reports nothing, so the run cannot tell which baselined findings it still
holds and counts none as fixed. The files are always listed last, with their reasons. When there is no new problem, the
totals line names the failure too:

```
✖ 1 file could not be parsed · 8 in baseline, 0 fixed
...
Error: could not parse 1 file(s), so nothing in them was checked:
  src/app/subs.cljs: Unexpected EOF. [at line 40, column 1]
```

All output formats work with `--baseline`:

```bash
clojure -M:run --baseline --output edn src/cljs/myapp   # {:new-issues [...] :baseline-issues [...] :fixed-issues [...] :exit-code 0}
clojure -M:run --baseline --output html src/cljs/myapp  # report.html with visual new/baseline distinction
```

The EDN report adds `:unreadable-files`, each `{:file :unreadable}` with an absolute path, when a file could not be
parsed.

## Strict mode

By default, fixed issues (present in baseline but no longer found) don't cause CI failure. Use `--strict-baseline` to
require baseline regeneration when issues disappear:

```bash
clojure -M:run --baseline --strict-baseline src/cljs/myapp
```

This prevents quiet drift where issues get "fixed by ignoring."

## Quiet mode

Suppress baseline issues from output, showing only new ones. Useful for PR comment bots:

```bash
clojure -M:run --baseline --quiet-baseline src/cljs/myapp
```

## Changed-files PR pattern

Combine `--files` with `--baseline` to check only files changed in a PR:

```bash
changed=$(git diff --name-only origin/main...HEAD | grep -E '\.clj[sc]?$' | paste -sd, -)
clojure -M:run --baseline --files "$changed" src/cljs/myapp
```

Note: `--baseline-write` cannot be combined with `--files` (would write a partial baseline).

Baseline settings live in `.cljs-patrol/config.edn` alongside every other setting — see
[Configuration file](../README.md#configuration-file). A CLI flag overrides what the file says.

## Rule levels

`--rules '{:idioms/* :off :idioms/cond-else-nil :error}' --fail-level error` keeps one idioms rule and blocks on its new
findings. A baseline write records all levels except `:off`. `--strict-baseline` fails on fixed entries of active rules
whatever the fail level. See [levels](severity.md#levels-and-fail-level).
