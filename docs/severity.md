# Severity tiers

Which rules block CI and which only report, and how to choose per tier or per rule with `--fail-on`.

[← back to the README](../README.md)

Without `--fail-on`, what fails depends on the run. A plain run fails when a group's own default check trips:
`re-frame`, `spade`, `typography`, `focus-ring`, `forbid-props` and `a11y` block on most of their findings, unused
registrations and styles included, while `reagent`, `docstrings`, `tests`, `css-order`, `layout` and `idioms` only
report. With `--baseline`, every new finding fails, whatever its tier. `--fail-on` replaces both with the rules you
name. Every issue is still reported regardless; only the exit code is gated.

## Tiers

**`bugs`** — silent runtime breakage: a registration overwritten, app-db clobbered, a control that a keyboard or
screen-reader user cannot reach, name or tell apart, and a Spade selector that matches nothing.

- `duplicate-subs`, `duplicate-events`
- `reg-event-fx-empty`, `reg-event-db-empty`, `reg-event-db-returning-effects`
- `img-alt-missing`, `invalid-tabindex`, `on-click-on-non-interactive`, `empty-interactive-element`,
  `missing-accessible-name`, `repeated-accessible-name`, `aria-live-contradicts-role`, `aria-hidden-focusable`,
  `nested-interactive-element`, `label-not-associated`, `aria-label-beside-visible-label`, `button-missing-type`,
  `non-focusable-tooltip-trigger`, `invalid-role`
- `discarded-hiccup`, `remounting-branch`, `controlled-input-dispatch`
- `pseudo-in-main-map`, `consecutive-self-selectors`, `spade-ampersand-not-at-start`,
  `spade-keyword-combinator-selector`
- `focus-ring-missing-outline`

**`deprecations`** — deprecated APIs and idiomatic violations that may break later.

- `deprecated-effects`, `defclass-as-sole-attr`, `defattrs-as-data`, `mixed-token-groups`
- `focus-ring-raw-shadow`
- `forbidden-prop`

**`cleanup`** — dead code, style noise, and suspicious references with no runtime impact.

- `unused-subs`, `unused-events`, `unused-styles`, `phantom-subs`, `phantom-events`
- `role-value-spelling`
- `reg-sub-=>-1-arity`, `reg-event-fx-db-only`, `reg-fx-public-fn`, `redundant-into-hiccup`, `empty-fragment-props`,
  `redundant-fragment`, `inline-component`, `inline-handler-logic`
- `docstring-summary`, `docstring-indentation`, `docstring-leading-trailing-whitespace`, `docstring-repeats-name`
- `css-property-order-outside-in`, `deftest-leading-article`, `assertion-message-inline`, `conditional-assertion`,
  `var-deref-in-test`, `js-hint-in-test`, `literal-constant-assertion`, `get-by-presence-check`, `lookup-helper-name`,
  `test-id-query-on-role`
- `form-after-split-map`, `split-map-after-sibling`, `nested-call-chain`, `short-thread`, `cond-else-nil`,
  `negated-test`, `into-empty`, `plus-minus-one`, `negated-equality`, `unconditional-cond-threading`,
  `vec-of-map-filter`, `bang-prefixed-binding`
- `commented-out-code`, `restating-comment`, `color-literal`

`dynamic-sites` is info-only — it never affects the exit code.

## Usage

```bash
clojure -M:run --fail-on bugs src/cljs/myapp
clojure -M:run --fail-on bugs,deprecations src/cljs/myapp
clojure -M:run --fail-on phantom-subs,duplicate-subs src/cljs/myapp
clojure -M:run --fail-on all src/cljs/myapp     # every classified rule blocks
```

Tier names, individual rule keys, and the meta value `all` can be mixed. Unknown tokens error with a hint.

## Output with --fail-on

Console output labels each finding `error` when its rule is in the failing set and `warning` otherwise, and the totals
count both:

```
src/app/subs.cljs
   5  error    :app.subs/users  duplicate-subs
  12  warning  :app.subs/old    unused-subs
  ...

✖ 4 problems (1 error, 3 warnings)
```

In a plain run without `--fail-on`, a finding is an `error` when it fails its group's own check. An info-only rule,
`dynamic-sites`, is labeled `info`. With `--baseline`, every new finding fails the run, so a new dynamic site is an
`error` there.

EDN output adds `:blocking-count`, `:warning-count`, and (for baseline mode) `:tier` on each issue. HTML output shows a
blocking badge and a tier-summary panel at the top.

## Listing rules

To see every rule and its tier (handy when picking what to put in `--fail-on`):

```bash
clojure -M:run --list-rules
clojure -M:run --only re-frame --list-rules    # scope to one group
```

## Composing with --baseline

This is the headline combo. With both `--baseline` and `--fail-on`, an issue causes exit 1 only if it is **both new (not
in baseline) and in a failing tier**:

```bash
# Adopting on a messy codebase: snapshot once, then block only new bugs in CI.
clojure -M:run --baseline-write src/cljs/myapp
clojure -M:run --baseline --fail-on bugs src/cljs/myapp
```

What this means for CI:

- Old issues already in the baseline: never block, regardless of tier.
- New issues in failing tiers (here, `bugs`): block CI immediately.
- New issues in non-failing tiers (deprecations, cleanup): printed as `warning` but don't block.

`--strict-baseline` still applies on top: fixed baseline issues always block when set, regardless of tier (forces
baseline regeneration).

## Greenfield project

For a project starting fresh, no baseline is needed:

```bash
clojure -M:run --fail-on bugs,deprecations src/cljs/myapp
```

This blocks on real problems while leaving cleanup items as visible warnings.

`--fail-on` can also be set in `.cljs-patrol/config.edn` — see [Configuration file](../README.md#configuration-file). A
CLI flag overrides what the file says.
