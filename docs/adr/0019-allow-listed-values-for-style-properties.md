# ADR 0019: Allow Only Listed Values For Configured Style Properties

## Status

Proposed, 2026-12-15

## Context

Some apps keep design tokens for style values other than colors, such as opacity and border radius:

```clojure
(ns app.tokens)

(def opacity-50 "0.5")
(def rounded-4 "4px")
(def border-2 "2px")
```

The rule of such an app is that a style uses a token for these properties, not a raw value. A raw `0.5` or `"4px"` does
not follow a change of the scale. A value that is not on the scale, such as `0.45` or `"5px"`, adds a step that the
design does not have.

Some raw values are correct and need no token. Opacity `0` and `1` show and hide an element, often in keyframes. Radius
`0` removes the corners, and `"50%"` makes a circle.

cljs-patrol is a static analysis tool for ClojureScript. It has these parts that this record uses:

- **Groups and levels.** Each rule belongs to a rule group. A group that needs config does nothing until its key is set
  in `.cljs-patrol/config.edn`. Each rule has a default level, and the `:rules` map changes it
  ([ADR 0018](0018-set-each-rules-level-in-one-map.md)).
- **Baseline.** A run with `--baseline` fails only on a finding that is not in `.cljs-patrol/baseline.edn`.
- **Style maps.** `style-blocks/style-maps` reads the base map and each nested selector map of a Spade declaration. The
  `focus-ring` group reads `defclass`, `defattrs` and `defglobal`.
- **Symbol resolution.** The `focus-ring` group resolves a symbol through the `ns` form to a fully qualified symbol. It
  gives nil for a local or for a name that no alias explains.
- **Precedents.** `colors` ([ADR 0014](0014-flag-color-literals-outside-token-namespaces.md)) reports color literals
  outside the token namespaces. `forbid-props` ([ADR 0015](0015-replace-prefer-tab-index-with-forbid-props-config.md))
  is a vector of config entries, each with its own message.

The `colors` approach does not work for these properties. A color literal has a shape that a rule can find in any
string. A number such as `0.5` or a string such as `"4px"` has no such shape: it can be a size, a chart option or test
data. A rule must know the property to know that the value is a style value.

Other linters solve the same problem in these ways:

| Linter                                     | What passes                                                                        |
| ------------------------------------------ | ---------------------------------------------------------------------------------- |
| stylelint-declaration-strict-value         | A variable or a function, or a value in `ignoreValues`. Properties are configured. |
| Mozilla `use-design-tokens`, border radius | `0`, `initial`, `unset`, `inherit`, or a `var(--border-radius-*)` token.           |
| Atlassian `ensure-design-token-usage`      | A token. The rule can replace a raw value with the matching token.                 |
| stylelint-scales `radii`                   | Any value on a configured numeric scale, raw or not.                               |

The Mozilla rule also reports a token of the wrong family, such as a spacing token used as a radius. A variable from
another family passes stylelint-declaration-strict-value.

## Decision

Add an opt-in rule group, `style-values`, with one rule, `unlisted-style-value`, in the `cleanup` tier with the default
level `:warning`. For each configured property, the rule reports a value that is not on the allow list of that property.
The allow list holds fully qualified token symbols and raw values.

- **Config.** A vector of entries. The group does nothing until it is set.

  ```clojure
  {:style-values
   [{:properties #{:opacity}
     :allow #{0 1 app.tokens/opacity-20 app.tokens/opacity-50}
     :message "Use an app.tokens/opacity-* token."}]}
  ```

  - `:properties`: a set of CSS property keywords, such as `:opacity` or `:border-top-left-radius`.
  - `:allow`: a set of fully qualified symbols, numbers and strings.
  - `:message`: what the finding says.

  An entry of another shape stops the run with a message that names it. Examples: a symbol that is not fully qualified,
  an unknown key, an empty `:properties`, or a property that another entry already names.

- **Where the rule reads.** Every style map of a top-level `defclass`, `defattrs`, `defglobal` and `defkeyframes`, base
  and nested selectors, and the `:style` map literal of a Hiccup element. The rule does not read plain `def` maps or
  data maps, because `{:opacity 0.5}` can be a chart option. It reads `.cljs` and `.cljc` files.
- **Which positions of a value.** The value itself. When the value is an `if`, `if-not`, `when`, `when-not`, `case` or
  `cond` form, the rule reads each result branch, to any depth. It does not read into other calls, such as `str`,
  `merge` or a function of the app.
- **A raw value.** A number, a string or a keyword passes when it matches a raw value on the list:
  - A number and its string form match, so `1` on the list allows `"1"`.
  - A keyword matches by its name, so `"inherit"` on the list allows `:inherit`.
  - A trailing ` !important` is ignored, so `0` on the list allows `"0 !important"`.
  - Any other raw value is reported.
- **A symbol.** The rule resolves the symbol to a fully qualified symbol, through an alias, a `:refer` or a top-level
  `def` of the same file. The symbol passes when the qualified symbol is on the list. Otherwise the rule reports it. So
  a token of another family, such as `app.tokens/border-2` as an opacity, and a local `def` that holds a raw value are
  reported.
- **Left alone.** A local binding, such as a function argument or a `let` name, and a symbol that does not resolve. The
  rule cannot know their values.
- **The hint.** The entry's `:message`.
- **Baseline identity.** The file, the name of the top-level form, the property and the value text. The line is not part
  of it.

## Options

### An allow list of qualified tokens and raw values (chosen)

- Good, because the config states the full rule of the app in one place: these tokens, and these few raw values.
- Good, because a token of the wrong family is reported, as in the Mozilla rule.
- Good, because a raw value that design approves goes on the list without a cljs-patrol release.
- Good, because the group names no app and no token. Any app can configure it.
- Bad, because the list repeats the names of the tokens. A new token must also go on the list. A missing token gives a
  finding, so the gap shows on the first use.
- Bad, because a list of many tokens makes a long config.

### A list of raw values only, with every symbol allowed (rejected)

- Good, because the config is short, as in stylelint-declaration-strict-value with `ignoreVariables`.
- Bad, because a token of another family passes, such as a border width used as a radius.
- Bad, because a local `def` that holds a raw value passes.

### A numeric scale (rejected)

Rejected because a raw value on the scale passes, as in stylelint-scales. The rule must make code use the tokens.

### Token namespaces, as in `colors` (rejected)

Rejected because one token namespace holds many families, such as opacity, radius and border width. A namespace cannot
tell which tokens are correct for a property.

### A name pattern, such as `app.tokens/opacity-*` (deferred)

- Good, because the config stays short when a family has many tokens.
- Good, because a new token of the family passes with no config change.
- Bad, because a pattern is a second syntax to parse, validate and document.
- Bad, because any def whose name matches the pattern passes, also a def that is not a token.

### The hint names the token with the same value (deferred)

- Good, because the author does not need to search the tokens, as in Atlassian's rule and in `colors`.
- Bad, because the rule must read the values of the listed tokens. A token in a file outside the run gives no value.

### A clj-kondo hook (rejected)

Rejected because a hook has no baseline. All findings must be fixed before the hook can block.

### Extend `forbid-props` (rejected)

Rejected because `forbid-props` checks prop names on elements. This rule checks the values of CSS properties in style
maps.

### Open point 1: a value with more than one part

A value such as `"8px 8px 0 0"` is one string. The rule compares the whole string to the list, so the value is reported.
The fix is `(str tokens/rounded-8 " " tokens/rounded-8 " 0 0")` or one longhand property for each corner. The rule does
not read into `str`, so `(str "4px")` also passes.

#### Compare the whole value (chosen)

- Good, because the rule has one comparison for every value.
- Bad, because `str` is a way around the rule.

#### Split a string into parts and check each part (deferred)

- Good, because each corner of a radius is checked.
- Bad, because the split must know which properties take more than one part, and how `calc(…)` and `var(…)` split.

### Open point 2: CSS custom properties

A custom property such as `:--card-radius` is a property keyword. An entry can name it, and the rule then checks it. The
rule does not follow `var(--card-radius)` to the property.

## Consequences

- With an entry for a property, the rule can block a new raw value or an unlisted token for that property in style maps
  and in Hiccup `:style` maps.
- The rule can be turned on for one property first. Another property is one more config entry, with no code change.
- The baseline holds the existing findings at adoption. An app can make the baseline small: first replace each raw value
  that has a token with the same value, and then turn on the entry.
- A value that comes from a local binding or from a call is not checked. Review must find these.
- Plain `def` maps, data maps and Garden `.clj` files are not checked.
- `(str "4px")` passes. Review must find this.
- After adoption, an existing clj-kondo hook for the same properties can be removed, so that each value is reported
  once.

## Confirmation

- The rule doc `docs/rules/style-values.md` leads with the examples of the Appendix. `docs_examples_test.clj` runs them.
- A test for each position: a base map, a nested selector, each of `defclass`, `defattrs`, `defglobal` and
  `defkeyframes`, a Hiccup `:style` map, and each branch form.
- A test for each value kind: a raw number, string and keyword, on and off the list. A number against its string form. A
  value with ` !important`.
- A test for each symbol kind: a token on the list through an alias, through a full name and through a `:refer`. A token
  of another family. A local `def` that holds a raw value. A local binding. A symbol that does not resolve.
- A test that each malformed config stops the run with a message, and that no config gives no finding.
- A test that two entries for different properties both apply, and that a property is checked only by its own entry.
- `baseline_test.clj` passes, so the rule has a baseline identity.
- Calibration on the test projects gives no finding without config.

## Implementation

1. The `style-values` group with the rule, the config validation, the tests and the rule doc.
2. A release.

## Revisit when

- A config needs more than 30 symbols on one allow list. Then consider name patterns.
- More than 5% of the findings of a run come from values in `str` or other calls that the rule does not read.
- A request needs the hint to name the token with the same value.
- A request needs each part of a value with more than one part to be checked.
- A request needs plain `def` maps or Garden `.clj` files to be checked.

## More Information

- Config precedent: [`docs/rules/forbid-props.md`](../rules/forbid-props.md#forbid-props-options)
- Token precedent: [ADR 0014](0014-flag-color-literals-outside-token-namespaces.md),
  [`docs/rules/colors.md`](../rules/colors.md)
- Style maps: [`src/cljs_patrol/style_blocks.clj`](../../src/cljs_patrol/style_blocks.clj)
- Symbol resolution: [`src/cljs_patrol/groups/focus_ring.clj`](../../src/cljs_patrol/groups/focus_ring.clj)
- Levels: [ADR 0018](0018-set-each-rules-level-in-one-map.md)
- [stylelint-declaration-strict-value 1.13.0](https://unpkg.com/stylelint-declaration-strict-value@1.13.0/README.md)
- [stylelint-scales 6.0.0, `radii`](https://unpkg.com/stylelint-scales@6.0.0/lib/rules/radii/README.md)
- [Atlassian eslint-plugin-design-system 16.22.1](https://unpkg.com/@atlaskit/eslint-plugin-design-system@16.22.1/README.md)
- [Mozilla `use-design-tokens`](https://firefox-source-docs.mozilla.org/code-quality/lint/linters/stylelint-plugin-mozilla/rules/use-design-tokens.html)
  (not pinned: the page has no versioned address)

## Appendix: rule doc examples

`unlisted-style-value` · default `:warning` · key `:style-values/unlisted-style-value` · cleanup · config
[`:style-values`](#style-values-options): a value of a configured style property that is not on its allow list.

```clojure
;; config {:style-values [{:properties #{:opacity} :allow #{0 1 app.tokens/opacity-50} :message "Use an app.tokens/opacity-* token."}]}

;; flagged
(defclass whisper-tone []
  {:opacity 0.5})

;; a branch
(defclass ledger-tone [hushed?]
  {:opacity (if hushed? 0.4 1)})

;; a token of another family
(defclass memo-tone []
  {:opacity tokens/border-2})

;; a nested selector
(defclass tile-tone []
  [:&:hover {:opacity "0.8"}])

;; a Hiccup :style map
[:span {:style {:opacity 0.6}} label]

;; fix
(defclass whisper-tone []
  {:opacity tokens/opacity-50})
```

**Left alone:**

```clojure
;; config {:style-values [{:properties #{:opacity} :allow #{0 1 app.tokens/opacity-50} :message "Use an app.tokens/opacity-* token."}]}

;; left alone: a raw value on the list
(defkeyframes drift-in []
  [:from {:opacity 0}]
  [:to {:opacity 1}])

;; a raw value on the list, with !important
(defclass cloak-tone []
  {:opacity "0 !important"})

;; a local binding
(defclass level-style [level]
  {:opacity level})

;; a call
(defclass faded-style []
  {:opacity (fade-step 2)})

;; a data map
(def gauge-options {:series [{:opacity 0.5}]})

;; a property with no entry
(defclass plaque-tone []
  {:border-radius "4px"})
```
