# Rule levels and severity tiers

A tier describes the kind of problem. A level controls how a finding is reported; the fail level sets when it blocks.

[← back to the README](../README.md)

## Levels and fail level

```edn
{:rules {:tier/bugs :error
         :idioms/* :off
         :idioms/cond-else-nil :error}
 :fail-level :warning}
```

`:off` omits findings, including baseline writes. `:info`, `:warning` and `:error` report them. A finding blocks at or
above `:fail-level`, in that order. The fail level accepts `:info`, `:warning` or `:error`; it defaults to `:error` for
a plain run and `:info` for `--baseline`. Baseline comparison only blocks on new findings.

Defaults preserve the previous checks: `:error` for rules their group's check names, `:warning` for other rules with a
tier, and `:info` for `dynamic-sites`. In particular, `reagent` fails on `discarded-hiccup`; its other rules default to
`:warning`. Every rule page and `--list-rules` shows the defaults.

Rule keys (`:idioms/cond-else-nil`) override group keys (`:idioms/*`), which override tier keys (`:tier/cleanup`), which
override defaults. Bare rule keys work while unique. Unknown keys, levels and fail levels list valid values. A rule of a
group that does not run is valid and has no effect.

```bash
clojure -M:run --rules '{:tier/bugs :error :tier/deprecations :warning :tier/cleanup :warning}' --fail-level error src
clojure -M:run --rules '{:idioms/* :off :idioms/cond-else-nil :error}' src
```

`--rules` takes an EDN map. Bare keys resolve in both config and flag maps before merging. A flag replaces the same
config key; specificity applies after merging. A flag tier key therefore does not override a config group key.
`--fail-level` replaces the configured threshold.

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

`dynamic-sites` has no tier and defaults to `:info`. It can block when the fail level is `:info`.

## Output

A blocking finding is labeled `error`; other findings retain their level, `info` or `warning`. EDN `:blocking-count`
counts blocking findings, and `:warning-count` counts every other reported finding, including info. In baseline mode,
these counts apply only to new findings. HTML marks blocking sections and shows "New: N blocking" in baseline mode.
Baselined findings retain the console label `baseline`.

## Listing rules

```bash
clojure -M:run --list-rules
clojure -M:run --only re-frame --rules '{:tier/cleanup :off}' --list-rules
```

Each entry shows its key, default level, current level, tier and platforms.

## Composing with --baseline

```bash
clojure -M:run --baseline-write src
clojure -M:run --baseline --rules '{:tier/bugs :error}' --fail-level error src
```

Only new findings at or above the fail level block. `--strict-baseline` also blocks on fixed entries of active rules,
regardless of level and fail level. Entries of `:off` rules and groups that did not run are outside the comparison. A
baseline write records every finding except `:off`, so changing a level does not change identities.

## Deprecated settings

`:disabled-rules` / `--disable-rules` map to `:off`. The flag still replaces the configured set. `:fail-on` /
`--fail-on` set named tiers and rules to `:error`, all other rules with tiers to `:warning`, and the fail level to
`:error`. `dynamic-sites` keeps its default. Disabled wins over fail-on. Empty fail-on means no fail-on, including the
normal default fail level for that run.

For example, `--fail-on bugs --disable-rules unused-styles` becomes:

```edn
{:rules {:tier/bugs :error
         :tier/deprecations :warning
         :tier/cleanup :warning
         :spade/unused-styles :off}
 :fail-level :error}
```

Each deprecated setting prints a warning to stderr with the replacement configuration. Mixing any deprecated setting
with `:rules`, `:fail-level`, `--rules` or `--fail-level`, across config and flags, is an error.

With deprecated `--baseline --fail-on bugs`, a new unselected dynamic site keeps its `:info` level but prints `warning`
for compatibility and does not block. With modern settings, such as
`--baseline --rules '{:tier/bugs :error}' --fail-level error`, it prints `info` and does not block.
