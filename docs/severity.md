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
tier, `:info` for `dynamic-sites`, and `:off` for an [opt-in rule](#opt-in-rules). In particular, `reagent` fails on
`discarded-hiccup`; its other rules default to `:warning`. Every rule page and `--list-rules` shows the defaults.

Rule keys (`:idioms/cond-else-nil`) override group keys (`:idioms/*`), which override tier keys (`:tier/cleanup`), which
override defaults. Rule ids are unique across groups, and bare rule keys name one rule. Unknown keys, levels and fail
levels list valid values. A rule of a group that does not run is valid and has no effect.

```bash
clojure -M:run --rules '{:tier/bugs :error :tier/deprecations :warning :tier/cleanup :warning}' --fail-level error src
clojure -M:run --rules '{:idioms/* :off :idioms/cond-else-nil :error}' src
```

`--rules` takes an EDN map. Bare keys resolve in both config and flag maps before merging. A flag replaces the same
config key; specificity applies after merging. A flag tier key therefore does not override a config group key.
`--fail-level` replaces the configured threshold.

## Opt-in rules

An opt-in rule defaults to `:off` and reports nothing until its own key, bare or qualified, sets a level, as in
`{:rules {:reagent/f-shorthand :warning}}`. A group key such as `:reagent/*` or a tier key such as `:tier/cleanup`
leaves it off, so a release that adds an opt-in rule changes nothing for a project until the project names it. Its rule
page has an **Opt-in.** note right under the key line that says why it is off by default, for example a newer form that
a project may choose not to adopt, or a rule whose false-finding rate is still being settled.

An opt-in rule is not an opt-in group. A group such as `colors` or `style-values` runs only when its config is present,
and its rules then report at their usual defaults.

A rule page's examples run under the page's `;; config` line, so the config line of an opt-in rule turns it on with its
own key.

## Tiers

**`bugs`** — silent runtime breakage: a registration overwritten, app-db clobbered, a control that a keyboard or
screen-reader user cannot reach, name or tell apart, and a Spade selector that matches nothing.

- `duplicate-subs`, `duplicate-events`
- `reg-event-fx-empty`, `reg-event-db-empty`, `reg-event-db-returning-effects`
- `img-alt-missing`, `invalid-tabindex`, `on-click-on-non-interactive`, `empty-interactive-element`,
  `missing-accessible-name`, `repeated-accessible-name`, `aria-live-contradicts-role`, `aria-hidden-focusable`,
  `nested-interactive-element`, `label-not-associated`, `aria-label-beside-visible-label`, `button-missing-type`,
  `non-focusable-tooltip-trigger`, `invalid-role`
- `discarded-hiccup`, `remounting-branch`, `controlled-input-dispatch`, `defclass-in-props-slot`, `defattrs-in-class`
- `pseudo-in-main-map`, `consecutive-self-selectors`, `spade-ampersand-not-at-start`,
  `spade-keyword-combinator-selector`, `comma-joined-value`
- `focus-ring-missing-outline`

**`deprecations`** — deprecated APIs and idiomatic violations that may break later.

- `deprecated-effects`, `defclass-as-sole-attr`, `defattrs-as-data`, `mixed-token-groups`
- `focus-ring-raw-shadow`
- `forbidden-prop`

**`cleanup`** — dead code, style noise, and suspicious references with no runtime impact.

- `unused-subs`, `unused-events`, `unused-styles`, `phantom-subs`, `phantom-events`
- `nested-text-element`, `role-value-spelling`
- `reg-sub-=>-1-arity`, `reg-event-fx-db-only`, `reg-fx-public-fn`, `redundant-into-hiccup`, `empty-fragment-props`,
  `redundant-fragment`, `inline-component`, `inline-handler-logic`, `effect-returns-undefined`, `f-shorthand`
- `docstring-summary`, `docstring-indentation`, `docstring-leading-trailing-whitespace`, `docstring-repeats-name`
- `css-property-order-outside-in`, `deftest-leading-article`, `assertion-message-inline`, `conditional-assertion`,
  `var-deref-in-test`, `js-hint-in-test`, `literal-constant-assertion`, `computed-color-literal`,
  `get-by-presence-check`, `lookup-helper-name`, `test-id-query-on-role`, `test-id-selector`, `callback-mock-atom`
- `form-after-split-map`, `split-map-after-sibling`, `nested-call-chain`, `short-thread`, `cond-else-nil`,
  `negated-test`, `into-empty`, `plus-minus-one`, `negated-equality`, `unconditional-cond-threading`,
  `vec-of-map-filter`, `bang-prefixed-binding`
- `commented-out-code`, `restating-comment`, `bare-see-pointer`, `color-literal`, `unlisted-style-value`,
  `str-joined-value`

`dynamic-sites` has no tier and defaults to `:info`. It can block when the fail level is `:info`.

## Output

The console labels blocking findings `error` and other findings `info` or `warning`, with separate totals for each.
Baselined findings retain the label `baseline` and are counted separately.

EDN adds no per-finding level label. `:blocking-count` counts blocking findings, and `:warning-count` counts every other
reported finding, including info. In baseline mode, these counts apply only to new findings.

HTML marks sections containing blocking findings with a `BLOCKING` badge; it adds no per-finding `info` or `warning`
label. Section counts include all reported findings. In baseline mode, the badge requires a new blocking finding, and
"New: N blocking, M warnings" counts only new findings, with nonblocking info included in warnings.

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

## Changed in 0.0.70

`:fail-on`, `--fail-on`, `:disabled-rules` and `--disable-rules` were removed. Each error names the setting and points
here. Update configs and CI commands in the same release:

| Old                                             | New                                                                                                   |
| ----------------------------------------------- | ----------------------------------------------------------------------------------------------------- |
| `{:disabled-rules #{:unused-styles}}`           | `{:rules {:spade/unused-styles :off}}`                                                                |
| `--disable-rules unused-styles`                 | `--rules '{:spade/unused-styles :off}'`                                                               |
| `{:fail-on [:bugs]}`                            | `{:rules {:tier/bugs :error :tier/deprecations :warning :tier/cleanup :warning} :fail-level :error}`  |
| `--fail-on bugs`                                | `--rules '{:tier/bugs :error :tier/deprecations :warning :tier/cleanup :warning}' --fail-level error` |
| `{:fail-on []}`                                 | Remove the setting to keep the plain and baseline fail-level defaults.                                |
| `{:disabled-rules #{}}` or `--disable-rules ''` | Remove the setting if no configured disabled rules need restoring.                                    |

The new settings select levels directly. Tiers not named stay at their default level unless a group or rule setting
changes it. Setting only `:tier/bugs :error` therefore does not reproduce the old `fail-on bugs` selection: cleanup
rules such as `unused-styles` still default to `:error`. The table explicitly lowers the other tiers. A selected tier
with no enabled rules previously fell back to the run's default checks; choose the intended levels explicitly for that
case. Rule ids are unique across groups, and bare keys name one rule.

An empty old `--fail-on ''` flag also replaced a nonempty configured `:fail-on` and restored the run's default checks.
Deleting that flag after migrating the config leaves the configured levels in effect and can change the exit status. For
that invocation, remove only the `:rules` entries migrated from `:fail-on` and its migrated `:fail-level` setting to use
the defaults. Keep the `:off` entries migrated from `:disabled-rules`. For example, with the old config
`{:fail-on [:bugs] :disabled-rules #{:unused-styles}}`, the invocation with `--fail-on ''` becomes a run with
`{:rules {:spade/unused-styles :off}}`: an unused style stays unreported and a plain run exits 0. If the migrated config
must stay, override the affected rules with their documented default levels, retain the disabled rules and pass
`--fail-level error` for a plain run or `--fail-level info` for a baseline run. For the `:fail-on [:bugs]` config in the
table, restore individual rules to their documented defaults rather than using tier keys, because defaults differ within
each tier. For example, to keep a plain run blocking on an unused Spade style with that migrated config, write
`--rules '{:spade/unused-styles :error}' --fail-level error`; restore other affected rules too if they run. An empty
flag with no configured selection can simply be removed.

The old `--disable-rules` replaced the configured set, including when its value was empty. `--rules` merges per key:
configured entries omitted by the flag stay in effect. Restore any configured rules that the old flag left enabled. For
example, with `{:rules {:spade/unused-styles :off}}`, a run that should turn off only `defattrs-as-data` needs
`--rules '{:spade/unused-styles :error :spade/defattrs-as-data :off}'`. Use the same normalized keys as the config when
restoring levels; group and rule keys still take precedence over tier keys.
