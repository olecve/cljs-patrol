# cljs-patrol

[![Test](https://github.com/olecve/cljs-patrol/actions/workflows/test.yml/badge.svg?branch=main)](https://github.com/olecve/cljs-patrol/actions/workflows/test.yml)
[![Release](https://img.shields.io/github/v/release/olecve/cljs-patrol)](https://github.com/olecve/cljs-patrol/releases/latest)
[![License](https://img.shields.io/github/license/olecve/cljs-patrol)](LICENSE)

Static analysis for ClojureScript UI codebases: dead and missing re-frame registrations, Spade CSS that silently matches
nothing, accessibility mistakes in Hiccup, and conventions on docstrings, tests and layout. See
[Rule groups](#rule-groups) for the full list.

## Usage

```bash
clojure -M:run [options] <source-dir> [<source-dir> ...]
clojure -M:run --help
```

Example:

```bash
clojure -M:run src/cljs/myapp
```

Scans skip `target/`, `node_modules/`, `out/` and any dot-directory, so a build that copies sources into its output does
not get reported twice.

Files are analyzed in parallel, as many at once as there are processors. `--jobs N` sets how many, up to 256, and
`--jobs 1` reads them one at a time. The output is the same either way.

By default, exits with code `1` when any blocking issue is found, making it suitable for CI pipelines. A file that
cannot be read or parsed fails the run too, since nothing in it was checked, and `--baseline-write` then writes nothing.
Rule levels and the blocking threshold are set with [`:rules` and `:fail-level`](docs/severity.md) and existing issues
can be ignored with [`--baseline`](docs/baseline.md).

### Standalone jar

Download a pre-built jar from [GitHub Releases](https://github.com/olecve/cljs-patrol/releases), with `VERSION` set to
the latest one:

```bash
VERSION=0.0.34
curl -sL "https://github.com/olecve/cljs-patrol/releases/download/v$VERSION/cljs-patrol-$VERSION.jar" -o cljs-patrol.jar
java -jar cljs-patrol.jar <source-dir>
```

Native binaries (`cljs-patrol-<version>-linux-x86_64`, `cljs-patrol-<version>-macos-aarch64`) are attached to each
release too — no JVM required.

## Rule groups

Analysis is split into independent rule groups. By default all groups run.

- **[`re-frame`](docs/rules/re-frame.md)** — unused, phantom and duplicate subscriptions and events, handlers that
  clobber app-db, deprecated effects
- **[`spade`](docs/rules/spade.md)** — unused styles, a `defattrs` whose result is changed or read as a map, selectors
  that compile to CSS matching nothing, and an opt-in check for nested text elements styled by tag
- **[`reagent`](docs/rules/reagent.md)** — a `defclass` that should be a `defattrs`, a redundant `into` around keyed
  Hiccup, a fragment's `{}` that keeps nothing from being read as props, a fragment around a single element, and a `let`
  binding holding a component written inline, logic in an inline event handler, and a controlled text input that
  dispatches on change
- **[`typography`](docs/rules/typography.md)** — mixed Figma typography token groups in a single style
- **[`style-values`](docs/rules/style-values.md)** — vectors that give commas and `str` calls that join values where a
  style property takes spaces, and unlisted values for configured style properties
- **[`colors`](docs/rules/colors.md)**: color literals outside configured token namespaces; off until configured.
- **[`focus-ring`](docs/rules/focus-ring.md)** — focus rings in Spade styles that lose the forced-colors outline or skip
  the design system's preset; off until configured
- **[`forbid-props`](docs/rules/forbid-props.md)** — props a codebase forbids on some elements or components, each with
  the reason, like ESLint's `react/forbid-dom-props`; off until configured
- **[`a11y`](docs/rules/a11y.md)** — accessibility in Hiccup: missing alt text and accessible names, controls a keyboard
  cannot reach, nested controls, labels that label nothing, invalid or abstract roles, opt-in role value spelling
- **[`tests`](docs/rules/tests.md)** — conventions on test code: test names, assertion messages, conditional assertions,
  var derefs, `^js` hints
- **[`react-testing-library-cljs`](docs/rules/react-testing-library-cljs.md)** — react-testing-library-cljs queries used
  where they cannot fail, such as a presence check on a `get-by-*` lookup, helpers whose name lacks the prefix of the
  lookup they return, a lookup by test id of an element a role query could find, and source code that selects an element
  by its test id, and (opt-in) a hand-rolled atom that records one callback
- **[`docstrings`](docs/rules/docstrings.md)** — bbatsov style-guide violations on every def (summary, indent,
  whitespace), and a docstring that only repeats its var's name
- **[`layout`](docs/rules/layout.md)** — the staircase cljfmt's `:split-keypairs-over-multiple-lines?` leaves behind and
  `cljfmt check` accepts
- **[`idioms`](docs/rules/idioms.md)** — code a core idiom says more plainly: three or more calls nested one inside
  another that a `->` or `->>` thread would read top to bottom, a thread with too few calls, a `cond` closing on an
  `:else nil` it returns anyway, an `if` or `when` whose test is a `not`, an `into` from a collection into an empty
  vector or set, a `+` or `-` of a literal `1` that `inc` or `dec` names, a `not` of an `=` that `not=` names, a
  `cond->` or `cond->>` clause whose test is `true`, a `vec` of a `map` or `filter` that `mapv` or `filterv` builds at
  once, and a binding with a leading `!`
- **[`comments`](docs/rules/comments.md)** — commented-out code, comments that restate the next line, and an opt-in
  check for a bare “See” pointer naming a nearby call
- **[`css-order`](docs/rules/css-order.md)** — Spade style properties out of the
  [order](docs/rules/css-order.md#property-order-tables) a stylelint config defines

Run only specific groups:

```bash
clojure -M:run --only re-frame src/cljs/myapp
clojure -M:run --only re-frame,spade src/cljs/myapp
```

Disable specific groups:

```bash
clojure -M:run --disable spade src/cljs/myapp
```

Set rule levels while keeping their groups enabled:

```bash
clojure -M:run --rules '{:spade/unused-styles :off :spade/defattrs-as-data :warning}' --fail-level error src
```

`:rules` accepts rule, group (`:spade/*`) and tier (`:tier/cleanup`) keys. A rule key wins over a group key, then a tier
key, then the rule's default. `:off` omits findings; `:info`, `:warning` and `:error` report them. `:fail-level` sets
the lowest blocking level: `:error` for a plain run, `:info` with `--baseline` by default. See
[Rule selection](docs/rules.md#rule-selection) and [Levels](docs/severity.md#levels-and-fail-level).

`--higher-order-weight N` overrides `:idioms :higher-order-weight` for one run. It requires a positive integer; see
[Idioms options](docs/rules/idioms.md#idioms-options).

The `docstrings`, `tests`, `layout`, `idioms` and `comments` groups are about Clojure rather than ClojureScript, and
`--experimental-clj` lets them read `.clj` files too — see
[Reading .clj files](docs/rules.md#experimental-reading-clj-files).

## Output

Console output is the default, laid out like ESLint's: findings grouped by file, one line each with the line, severity,
message and rule, then the totals and a docs link per rule that fired.

```
test/app/views_test.cljs
  14  warning  (is (some? (s/get-by-text "Saved"))): s/get-by-text throws on a miss, so this check never fails. Use s/query-by-text.  get-by-presence-check
  31  warning  save-button: Rename to get-save-button, after the get-by-role lookup it returns.                                       lookup-helper-name

✖ 2 problems (0 errors, 2 warnings)

Rule docs:
  get-by-presence-check  https://github.com/olecve/cljs-patrol/blob/main/docs/rules/react-testing-library-cljs.md#get-by-presence-check
  lookup-helper-name     https://github.com/olecve/cljs-patrol/blob/main/docs/rules/react-testing-library-cljs.md#lookup-helper-name
```

Two other formats are available.

### HTML report

Generate a self-contained HTML report instead of console output:

```bash
clojure -M:run --output html src/cljs/myapp
```

Writes `report.html` in the current directory and prints the summary counts to stdout. File entries in the report are
clickable VS Code links (`vscode://file/...`) that open the file at the exact line. Combinable with other flags:

```bash
clojure -M:run --only re-frame --output html src/cljs/myapp
```

### EDN output

Print structured EDN to stdout for programmatic or AI-assisted analysis:

```bash
clojure -M:run --output edn src/cljs/myapp
```

File paths in the output are absolute, making it easy to read files directly. The output includes a `:suggestions` map
with a short fix for each issue type, and a `:docs` map with the URL of each rule's section in the docs of the running
version (`docs/rules/<group>.md` in this repository), where the edge cases and examples live. Combinable with other
flags:

```bash
clojure -M:run --only re-frame --output edn src/cljs/myapp
```

## Checking only some files

Limit results to a subset of files while still analyzing the full codebase for cross-reference context:

```bash
clojure -M:run --files src/app/subs.cljs,src/app/events.cljs src/cljs/myapp
```

`--files` takes a **single comma-separated string** of file paths. The positional arguments after it are always the
source directories to analyze. Do not pass file paths as positional source-dir arguments.

All source directories in a run share cross-reference context. Passing `src test` joins registrations and uses across
both folders, just as scanning their parent does. Each finding stays with the directory that contains it. Overlapping
roots contribute each file once to the evidence. A finding in a shared file appears in each supplied root that contains
it. With `--files`, rules choose representative sites from the files being reported.

This is useful in CI to surface only issues in files changed by a pull request, while phantom/duplicate detection still
considers the whole codebase. Combinable with other flags:

```bash
clojure -M:run --output edn --files src/app/subs.cljs src/cljs/myapp
```

## Timings

`--timings` prints where the run spent its time to stderr, so stdout stays the same in every output mode:

```bash
clojure -M:run --timings src/cljs/myapp
```

It lists the phases (file discovery, parsing, the walk over every node, each group's cross-file analysis, and the
baseline comparison and report), the time each group spent in its handlers during the walk and in its analysis, and the
10 slowest files. Parse, walk and handler times add up over files, so with files analyzed in parallel they can exceed
the total, which runs from the start of the run to its exit, JVM startup aside. Timings cover a run that starts
analysis; `--list-rules` and argument errors print none.

## Documentation

- **[What it detects](docs/rules.md)** — every rule, what it flags, and what it deliberately leaves alone, one page per
  rule group
- **[Baseline](docs/baseline.md)** — adopting on a codebase that already has findings: snapshot what is there, then
  block only what is new
- **[Severity tiers](docs/severity.md)** — which rules block CI, and setting rule levels and the blocking threshold
- **[Mutation testing](docs/mutation-testing.md)** — for contributors: plant one small bug at a time in a rule and check
  the tests notice, why it is needed, how to run it and how to read its report

## Configuration file

Every setting can live in `.cljs-patrol/config.edn`, where it persists for the project and for CI:

```edn
{:rules {:tier/bugs :error
         :re-frame/deprecated-effects :error
         :spade/unused-styles :off}
 :fail-level :error
 :baseline {:path ".cljs-patrol/baseline.edn"
            :strict false
            :quiet false}
 :css-order {:order :recess}
 :a11y {:component-aliases {my.ui/drawer :dialog}
        :data-calls #{app.views/render-views! app.test-helpers/*}
        :label-components {my.ui/field :label}
        :label-styles #{my.ui.styles/field-label}
        :tooltip-components #{my.ui/tooltip}
        :role-value :string}
 :react-testing-library-cljs {:test-id-elements {my.ui/button :button}}
 :tests {:paths ["test"]
         :lint-as {my.test/deftest clojure.test/deftest
                   my.test/is clojure.test/is
                   my.test/testing clojure.test/testing}}
 :layout {:split-map-after-symbol true}
 :idioms {:min-calls 3 :higher-order-weight 1}
 :spade {:nested-text-elements #{"p" "span"}}
 :style-values [{:properties #{:opacity}
                 :allow #{0 1 app.tokens/opacity-50}
                 :message "Use an app.tokens/opacity-* token."}]
 :colors {:allowed-namespaces #{my.ui.styles.tokens}}
 :focus-ring {:approved-shadows #{my.ui.styles.focus-rings/primary-shadow}}
 :forbid-props [{:prop :tabIndex
                 :disallowed-for :native
                 :message "Use :tab-index."}
                {:prop :tabindex
                 :disallowed-for :native
                 :message "Use :tab-index."}
                {:prop :aria-disabled
                 :disallowed-for #{:button my.ui/button}
                 :message "Use :disabled."}]
 :experimental-clj true}
```

A CLI flag overrides the matching setting. `--rules` merges per key: it replaces only a matching normalized key, after
bare rule ids resolve to qualified keys. For example, with `{:rules {:idioms/* :off}}`,
`--rules '{:tier/cleanup :error}'` keeps idioms off: the group selector is more specific than the tier selector. Use
`--rules '{:idioms/* :error}'` to replace that group setting. See [Rule selection](docs/rules.md#rule-selection) for
`:rules`, [Severity tiers](docs/severity.md) for `:fail-level`, [Baseline](docs/baseline.md) for `:baseline`,
[Property-order tables](docs/rules/css-order.md#property-order-tables) for `:css-order`,
[A11y component aliases](docs/rules/a11y.md#a11y-component-aliases), [Data calls](docs/rules/a11y.md#data-calls),
[Role values](docs/rules/a11y.md#role-values), [Label components](docs/rules/a11y.md#label-components),
[Label styles](docs/rules/a11y.md#label-styles) and [Tooltip components](docs/rules/a11y.md#tooltip-components) for
`:a11y`, [Test id elements](docs/rules/react-testing-library-cljs.md#test-id-elements) for
`:react-testing-library-cljs`, [Test paths](docs/rules/tests.md#test-paths) for `:tests`,
[Layout options](docs/rules/layout.md#layout-options) for `:layout`,
[Colors options](docs/rules/colors.md#colors-options) for `:colors`,
[Style values options](docs/rules/style-values.md#style-values-options) for `:style-values`,
[Focus ring options](docs/rules/focus-ring.md#focus-ring-options) for `:focus-ring`,
[Forbid props options](docs/rules/forbid-props.md#forbid-props-options) for `:forbid-props`,
[Idioms options](docs/rules/idioms.md#idioms-options) for `:idioms`, and
[Reading .clj files](docs/rules.md#experimental-reading-clj-files) for `:experimental-clj`. A flag written
`--no-experimental-clj` turns that last one off for one run.

## License

Copyright © 2026 Oleg Tsvetkov

Distributed under the [Eclipse Public License 2.0](LICENSE).
