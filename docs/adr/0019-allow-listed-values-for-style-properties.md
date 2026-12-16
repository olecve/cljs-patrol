# ADR 0019: Allow Only Listed Values For Configured Style Properties

## Status

Accepted, 2026-12-15 (proposed 2026-12-15); partially superseded by ADR 0020

## Outcome

2026-12-15: Implemented in CP-0149: the opt-in group validates its allow lists, reads the selected Spade style maps and
core branch results, and reports values with the configured message. Selector paths use heads only, and baselines track
written values without line numbers. Rule documentation examples, focused tests and a fixture cover the read boundary
and baseline adoption. A release remains a separate step after merge.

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
`0` removes the corners.

cljs-patrol is a static analysis tool for ClojureScript. It has these parts that this record uses:

- **Groups and levels.** Each rule belongs to a rule group. A group that needs config does nothing until its key is set
  in `.cljs-patrol/config.edn`. Each rule has a default level, and the `:rules` map changes it
  ([ADR 0018](0018-set-each-rules-level-in-one-map.md)).
- **Baseline.** With `--baseline` and the default fail level, a new finding fails the run and a finding in
  `.cljs-patrol/baseline.edn` does not. ADR 0018 describes the other fail levels and `--strict-baseline`.
- **Style maps.** `style-blocks/style-maps` reads the base map of a Spade declaration and the map of each nested
  selector vector, when the map is written directly in the declaration or in a selector vector. It does not read into a
  call, such as `(at-media …)` or `(if …)`.
- **Alias resolution.** `parser/resolve-full-symbol` resolves `alias/name` through the aliases of the `ns` form. It
  gives nil for an alias that the `ns` form does not declare.
- **Head resolution.** `heads/resolve-head` resolves the head of a call through the `ns` form, and checks local bindings
  first. So a parameter named `when` does not resolve to core.
  [CP-0147](../../backlog/tasks/cp-0147%20-%20reagent-follow-let-and-do-tails-in-effect-returns-undefined.md) made
  `effect-returns-undefined` follow `if`, `when` and similar forms only when the head resolves to core and is written
  with its core name.
- **Precedents.** `colors` ([ADR 0014](0014-flag-color-literals-outside-token-namespaces.md)) reports color literals
  outside the token namespaces. `forbid-props` ([ADR 0015](0015-replace-prefer-tab-index-with-forbid-props-config.md))
  gives each config entry its own message.

The `colors` approach does not work for these properties. A color literal has a shape that a rule can find in any
string. A number such as `0.5` or a string such as `"4px"` has no such shape: it can be a size, a chart option or test
data. A rule must know the property to know that the value is a style value.

Other linters solve the same problem in these ways:

| Linter                                | What passes                                                                          |
| ------------------------------------- | ------------------------------------------------------------------------------------ |
| stylelint-declaration-strict-value    | A variable or a function, or a value in `ignoreValues`. Properties are configured.   |
| Mozilla `use-design-tokens`, radius   | `0`, `initial`, `unset`, `inherit`, or a radius token. `2px` and `50%` are reported. |
| Mozilla `use-design-tokens`, opacity  | `0`, `1`, `initial`, `unset`, `inherit`, or an opacity token. `0.5` is reported.     |
| Atlassian `ensure-design-token-usage` | A token. The rule can replace a raw value with the matching token.                   |
| stylelint-scales `radii`              | Any value on a configured numeric scale, raw or not.                                 |

The Mozilla rule also reports a token of the wrong family, such as a spacing token used as a radius. A variable from
another family passes stylelint-declaration-strict-value.

## Decision

Add an opt-in rule group, `style-values`, with one rule, `unlisted-style-value`, in the `cleanup` tier with the default
level `:warning`. For each configured property, the rule reports a value in a Spade style map that is not on the allow
list of that property. The allow list holds fully qualified token symbols and raw values. The rule reads only what it
can read without a scope analysis, and leaves the rest alone.

- **Config.** A vector of entries. The group does nothing until it is set.

  ```clojure
  {:style-values
   [{:properties #{:opacity}
     :allow #{0 1 app.tokens/opacity-20 app.tokens/opacity-50}
     :message "Use an app.tokens/opacity-* token."}]}
  ```

  - `:properties`: required. A non-empty set of keywords without a namespace, such as `:opacity` or
    `:border-top-left-radius`.
  - `:allow`: required. A set of numbers, strings and symbols. Each symbol has a namespace. An empty set is valid: then
    every value that the rule checks is reported.
  - `:message`: required. A non-blank string. The finding says it.

  Any other shape stops the run with a message that names it. Examples: a list in place of the vector, an unknown key, a
  missing key, a symbol without a namespace, a property keyword with a namespace, or a property that another entry
  already names.

- **Where the rule reads.** The top-level forms of `.cljs` and `.cljc` files whose head resolves to
  `spade.core/defclass`, `defattrs`, `defglobal` or `defkeyframes`. A macro of another namespace with the same name is
  not read. In a `.cljc` file, the rule reads the `:cljs` branch, as the other groups for the browser do. In each form,
  it reads the maps that `style-blocks/style-maps` gives. It does not read Hiccup `:style` maps, `def` maps, data maps
  or maps inside a call, such as `(at-media …)`, `(merge …)` or `(if p {…} {})`.
- **Property keys.** A key matches a configured property when it is a keyword or a string with the same name. So
  `:opacity` and `"opacity"` both match `:opacity`. The case stays as written, also for a custom property such as
  `:--card-radius`.
- **Branches.** When a value is an `if`, `if-not`, `when`, `when-not`, `case` or `cond` form, and its head resolves to
  core and is written with its core name, the rule reads its result positions, to any depth:
  - `if` and `if-not`: the then and else forms.
  - `when` and `when-not`: the last body form.
  - `case`: the result of each clause and the default. Not the test constants.
  - `cond`: the result of each clause. Not the tests.
- **A raw value.** The rule compares text:
  - A number has its text as written, such as `0.5` or `1.0`. A string has its content. A keyword has its name.
  - A number on the allow list has its printed text, so `1` allows `1` and `"1"`, and does not allow `1.0`.
  - Before the compare, the rule removes a trailing `!important`, in any case, with or without a space before it, and
    trims the text. So `0` on the list allows `"0 !important"` and `"0!IMPORTANT"`.
  - Any other number, string or keyword is reported.
- **A symbol.** The rule checks only a symbol written with a namespace:
  - `alias/name`, when the `ns` form declares the alias. The rule resolves it to the full name.
  - `full.namespace/name`, when the namespace has a dot and is not an alias. The rule takes it as written.
  - The symbol passes when its full name is on the list. Otherwise the rule reports it. So a token of another family,
    such as `app.tokens/border-2` as an opacity, is reported.
- **Left alone.** A symbol without a namespace, such as a local, a `:refer` or a `def` of the same file. A symbol whose
  namespace part has no dot and is not an alias that the `ns` form declares. `nil`, booleans, vectors, maps and calls
  other than the branch forms above.
- **The hint.** The entry's `:message`.
- **Baseline identity.** The file, the name of the top-level form, the selector path, the property and the value text.
  The selector path holds only the selector head of each nested vector, so a change to another value in the same block
  does not change it. The line is not part of it. Two equal values with the same property under the same selector of one
  form have one identity, as in ADR 0014.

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

### A numeric scale (rejected)

Rejected because a raw value on the scale passes, as in stylelint-scales. The rule must make code use the tokens.

### Token namespaces, as in `colors` (rejected)

Rejected because one token namespace holds many families, such as opacity, radius and border width. A namespace cannot
tell which tokens are correct for a property.

### Symbols without a namespace (deferred)

- Good, because a `:refer` of a token and a `def` of the same file that holds a raw value would be checked.
- Bad, because the rule must then tell a local from a `:refer` or a `def` with the same name. That needs the scope at
  each use, such as a function argument named like a referred token. A symbol with a namespace cannot be a local.

### Hiccup `:style` maps (deferred)

- Good, because inline styles would be checked too.
- Bad, because the rule must tell a Hiccup element from a data vector, such as a re-frame event vector, and decide which
  components and interop forms count. The Spade forms need none of this.

### Maps inside calls, such as `at-media` (deferred)

- Good, because styles under a media query would be checked.
- Bad, because the rule must tell the style body from the query map. A rule for `:max-width` would otherwise report the
  query itself.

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

A value such as `"8px 8px 0 0"` is one string. The rule compares the whole string to the list, so the value is reported,
unless the whole string is on the list. The fix is `(str tokens/rounded-8 " " tokens/rounded-8 " 0 0")` or one longhand
property for each corner. The rule does not read into `str`, so `(str "4px")` also passes.

#### Compare the whole value (chosen)

- Good, because the rule has one comparison for every value.
- Bad, because `str` is a way around the rule.

#### Split a string into parts and check each part (deferred)

- Good, because each corner of a radius is checked, as in the Mozilla rule.
- Bad, because the split must know which properties take more than one part, and how `calc(…)` and `var(…)` split.

### Open point 2: CSS custom properties

#### A custom property is a property key (chosen)

- Good, because an entry can name a custom property such as `:--card-radius`, and the rule then checks it with no extra
  code.
- Bad, because the rule does not follow `var(--card-radius)` to the property that sets it.

## Consequences

- With an entry for a property, the rule can block a new raw value or an unlisted token for that property in the style
  maps of top-level Spade forms.
- The rule can be turned on for one property first. Another property is one more config entry, with no code change.
- The baseline holds the existing findings at adoption. An app can make the baseline small: first replace each raw value
  that has a token with the same value, and then turn on the entry.
- These values are not checked, and review must find them:
  - a value from a local, a `:refer`, a `def` of the same file or a call, such as `(str "4px")`;
  - a value in a Hiccup `:style` map, a `def` map, a data map or a map inside a call, such as `at-media`;
  - a value in a Garden `.clj` file.
- Two equal values under the same selector of one form share one baseline entry. A fix of one leaves the other in the
  baseline.
- After adoption, an existing clj-kondo hook for the same properties can be removed, so that each value is reported
  once.

## Confirmation

- The rule doc `docs/rules/style-values.md` leads with the examples of the Appendix. `docs_examples_test.clj` runs them.
- A test for each form: `defclass`, `defattrs`, `defglobal` and `defkeyframes`, a base map and a nested selector, and a
  `.cljc` file with a `:clj` branch that gives no finding. A form whose head resolves to another namespace, such as
  `(other/defclass …)`, gives no finding.
- A test for each position that is not read: a Hiccup `:style` map, a `def` map, a map in `at-media`, and a map in
  `(if p {…} {})`.
- A test for property keys: a keyword key, a string key, and a custom property.
- A test for each branch form and its result positions: the else of `if`, the last form of `when`, the default of
  `case`, a `case` test constant that gives no finding, a `cond` test that gives no finding, and a head written with
  another name, such as `(other/when …)`, that gives no finding. A local named `when`, as in
  `(defclass tone [when level] {:opacity (when level 0.5)})`, gives no finding.
- A test for raw values: a number, a string and a keyword, on and off the list; `1` against `"1"` and `1.0`;
  `!important` with and without a space, in upper case.
- A test for symbols: a listed token through an alias and through a full name; a token of another family; a symbol
  without a namespace; a namespace part with no dot that the `ns` form does not declare.
- A test that `nil`, a boolean and a vector give no finding.
- A test that each malformed config stops the run with a message, that an empty `:allow` reports every checked value,
  that a property keyword with a namespace is refused, and that no config gives no finding.
- A test that two entries for different properties both apply, and that a property is checked only by its own entry.
- A baseline test: a second value under another selector of the same form is new, and a value that moves to another line
  is not, and a change to another value of the same block, as in `[:section [:a {:opacity 0.5 :color :red}]]`, keeps the
  identity.
- Calibration on the test projects gives no finding without config.

## Implementation

1. The `style-values` group with the rule, the config validation, the tests and the rule doc.
2. A release.

## Revisit when

- A config needs more than 30 symbols on one allow list. Then consider name patterns.
- An audit of an app that uses the rule finds more than 10 raw values in calls, such as `str`, in style maps.
- A request needs Hiccup `:style` maps, maps inside `at-media` or symbols without a namespace to be checked.
- A request needs the hint to name the token with the same value.
- A request needs each part of a value with more than one part to be checked.

## More Information

- Config precedent: [`docs/rules/forbid-props.md`](../rules/forbid-props.md#forbid-props-options)
- Token precedent: [ADR 0014](0014-flag-color-literals-outside-token-namespaces.md),
  [`docs/rules/colors.md`](../rules/colors.md)
- Style maps: [`src/cljs_patrol/style_blocks.clj`](../../src/cljs_patrol/style_blocks.clj)
- Alias resolution: [`src/cljs_patrol/parser.clj`](../../src/cljs_patrol/parser.clj)
- Levels and baseline runs: [ADR 0018](0018-set-each-rules-level-in-one-map.md)
- [stylelint-declaration-strict-value 1.13.0](https://unpkg.com/stylelint-declaration-strict-value@1.13.0/README.md)
- [stylelint-scales 6.0.0, `radii`](https://unpkg.com/stylelint-scales@6.0.0/lib/rules/radii/README.md)
- [Atlassian eslint-plugin-design-system 16.22.1](https://unpkg.com/@atlaskit/eslint-plugin-design-system@16.22.1/README.md)
- Mozilla `use-design-tokens`:
  [rule doc](https://github.com/mozilla-firefox/firefox/blob/8149f26fe995690ee5115b5d206c5ac06ee3d869/docs/code-quality/lint/linters/stylelint-plugin-mozilla/rules/use-design-tokens.md),
  [radius tests](https://github.com/mozilla-firefox/firefox/blob/8149f26fe995690ee5115b5d206c5ac06ee3d869/tools/lint/stylelint/stylelint-plugin-mozilla/tests/use-design-tokens.border-radius.tests.mjs),
  [opacity tests](https://github.com/mozilla-firefox/firefox/blob/8149f26fe995690ee5115b5d206c5ac06ee3d869/tools/lint/stylelint/stylelint-plugin-mozilla/tests/use-design-tokens.opacity.tests.mjs)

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
  {:opacity app.tokens/border-2})

;; a nested selector
(defclass tile-tone []
  [:&:hover {:opacity "0.8"}])

;; a keyframe
(spade.core/defkeyframes drift-in []
  [:from {:opacity 0.2}]
  [:to {:opacity 1}])

;; fix
(defclass whisper-tone []
  {:opacity app.tokens/opacity-50})
```

**Left alone:**

```clojure
;; left alone: a raw value on the list
(spade.core/defkeyframes ebb-out []
  [:from {:opacity 1}]
  [:to {:opacity 0}])

;; a raw value on the list, with !important
(defclass cloak-tone []
  {:opacity "0 !important"})

;; a local binding
(defclass level-style [level]
  {:opacity level})

;; a call
(defclass faded-style []
  {:opacity (fade-step 2)})

;; a Hiccup :style map, not read in v1
[:span {:style {:opacity 0.6}} label]

;; a data map
(def gauge-options {:series [{:opacity 0.5}]})

;; a property with no entry
(defclass plaque-tone []
  {:border-radius "4px"})
```
