# ADR 0020: Read Style Values In Calls, Shared Styles And Props

## Status

Accepted, 2026-12-16 (proposed 2026-12-16); partially superseded by ADR 0021

## Outcome

2026-12-16: Implemented in CP-0152, CP-0153 and CP-0154. The release is a separate step after the merge.

## Context

`unlisted-style-value` ([ADR 0019](0019-allow-listed-values-for-style-properties.md)) reports a value of a configured
style property that is not on its allow list. It reads only the maps written directly in a Spade declaration. ADR 0019
defers the other places. Its "Revisit when" names a request to check maps in `at-media` and Hiccup `:style` maps, and
that request now exists.

These raw values pass today:

```clojure
;; a step of a thread
(defclass latch-tone [{:keys [latched?]}]
  (cond-> {:display :flex}
    latched? (assoc :opacity "0.45")))

;; a map in a call
(defclass plinth-tone [hoisted?]
  (merge {:display :flex}
         (when hoisted? {:opacity 0.7})))

;; the body of a media query
(defattrs glow-tone []
  (at-media {:prefers-reduced-motion :reduce}
            {:opacity 0.6}))

;; a shared style
(def bare-lever
  (list {:cursor :pointer}
        [:&:disabled {:opacity 0.5}]))

(defclass lever-tone []
  bare-lever)

;; an inline style
[:span {:style {:opacity 0.6}} label]

;; a prop that a component passes to a style
[glyphs/spinner {:opacity "0.45"}]

;; a nested props map
[glyphs/item {:icon-props {:opacity 0.2}}]

;; a merged props map
[glyphs/bar (r/merge-props props {:style {:opacity 0.2}})]

;; a string built by a call
(defclass echo-tone []
  {:opacity (str "0." 5)})
```

The rule also compares a `var(…)` string as a whole. So a config needs one entry for each variable, such as
`"var(--panel-shown, 0)"`, although `0` is on the list.

The question is how to read these places and not report data. A chart option can have the same key and need a plain
number.

## Decision

The rule reads a value when the code shows that the map is a style. There are four kinds of evidence. Everything else
stays unread.

- **A form in a Spade declaration.** The rule follows a fixed list of calls:
  - Core `if`, `if-not`, `when`, `when-not`, `case` and `cond`: the results.
  - Core `merge` and `list`, and `reagent.core/merge-props`: each argument.
  - Core `assoc`: the map, and each added key and value.
  - Core `->` and `cond->`: the first form, and each `assoc`, `merge` and `merge-props` step. Not the tests of `cond->`,
    and no other step.
  - `at-media`, `at-supports` and `at-container`, from `garden.stylesheet` or without a require, as Spade accepts them:
    each argument after the query. Not the query.

  A core head must resolve to core and be written with its core name, as in ADR 0019. The first form of a selector
  vector is a selector, so a call there is not read.

- **A name in a style position.** A symbol there can name a `def` in the same file or in another file of the run. The
  rule reads the value of that `def` with the same list of forms, and follows names in it too. It reports the value
  once, at the `def`. A `def` that no style uses is data and is not reported. A name with more than one `def` in a file
  is ambiguous and is not read. A local with the same name is not followed.
- **The `:style` prop of a Hiccup element.** The element has a known HTML or SVG tag or a symbol as its head. The shared
  Hiccup checks exclude quoted forms, re-frame event vectors and data `def` vectors.
- **A prop that the config names.** The rule cannot know which props a component passes to its style, so the config says
  it. An entry takes two optional keys. The rule then reads the literal props map, or a call from the list above.
  - `:components` says whose own props count: a non-empty set of symbols with a namespace, where `app.glyphs/*` names
    every component of a namespace, or `:all` for every component. With a set, the rule also reads a component in a data
    vector. With `:all`, it does not. A binding vector, such as `[options {…}]` in a `let`, is no component, and an
    attribute of an HTML or SVG tag is not a component prop.
  - `:nested-props` names the props that hold a props map for another component, such as `:icon-props`: a non-empty set
    of keywords without a namespace. They count on every element, to any depth, and so does a `:style` in them.

  ```clojure
  {:style-values
   [{:properties #{:opacity}
     :allow #{0 1 app.tokens/opacity-50}
     :components :all
     :nested-props #{:icon-props}
     :message "Use an app.tokens/opacity-* token."}]}
  ```

  A prop that holds other data, such as `:options` of a chart, is not read, also with `:all`. A prop key with a
  namespace is data.

**The parts of a value.** A string passes when the whole text is on the list, or when each part is. The parts are
separated by whitespace outside parentheses, so `"0 0"` passes when `0` is on the list, and `calc(…)` is one part. A
part that is one `var(--name, fallback)` call counts as its fallback, which can be another `var(…)` call. A
`var(--name)` without a fallback is reported, unless it is on the list.

**A string built by `str`.** The rule joins the literal arguments of a core `str` call and checks the parts of the text.
An argument that is a symbol with a namespace counts as that symbol when it is a full part or a full fallback. A number,
string, keyword, character, boolean or `nil` has the text that ClojureScript prints, so `(str 1.0)` is `"1"` and
`(str nil)` is empty. A part that joins text with a local, a call or a symbol, such as `(str size "px")`, is unknown and
is left alone.

**Baseline identity.** The fields stay the same. For a shared style, the name is the name of the `def`. For a prop, the
selector holds the element head, and `:style` for an inline style. A value that the rule already reported keeps its
identity. A call that gives a style in a selector vector is not part of the selector path, unless the vector also holds
a map or a block. The text of a `str` call has no line breaks.

## Options

### Read where the code shows a style (chosen)

- Good, because each place has its own evidence, and a data map without evidence stays unread.
- Good, because a shared style is reported once, at the place to fix.
- Bad, because a project that already uses the rule can get new findings after the upgrade.
- Bad, because a run on a part of a project can miss the use of a shared style. Then the rule reports less, not more.

### Read every map with a configured property (rejected)

Rejected because chart options and other data use the same keys.

### Read every call in a Spade declaration (rejected)

Rejected because a call can take a map that is not a style, such as the query of `at-media` or the options of a helper.

### Find the components without config (rejected)

Rejected because the rule must then follow a prop through each component to its style. A wrong guess reports data. A
project that wants every component sets `:components :all`.

### Read every nested props map (rejected)

Rejected because a nested map such as `:options` can be data, and its name is the only difference.

### Keep a `var(…)` string whole (rejected)

Rejected because the list then grows with each variable, and the entry says nothing new about the allowed values.

## Consequences

- The shapes in the Context are reported. A component prop and a nested prop need config.
- `(str "0.5")` is no longer a way around the rule. This replaces a part of open point 1 in ADR 0019.
- A config can drop its `var(…)` entries when the fallbacks are on the list.
- A project that uses the rule can need a baseline refresh after the upgrade. The release notes must say so.
- These values are still not checked: a value from a local or an unknown call, text joined with one, such as
  `(str size "px")`, a prop that the config does not name, a form with `#_` before its head, and Garden `.clj` files.
- The rule does not model every odd form. It can miss a call in the first block of a `defglobal`, a string key of a
  component prop, and a namespaced map literal. It can report a Hiccup-shaped vector that is a lookup key or a `case`
  constant, and a shared style whose name gets a second `def` inside another form.
- The shared Hiccup check reads a vector in `(quote …)`, `#js` or `comment` as an element. CP-0155 covers it for every
  rule.

## Confirmation

- A test for each followed call, with a step, test or query that is not read.
- A test for a local, another namespace and an unknown call, each with no finding.
- A test for a shared style in the same file, in another file, through a refer and through another shared style, for a
  cycle, and for a `def` that no style uses.
- A test for `:style` on a tag and on a component, and for an event vector and a chart option with no finding.
- A test for `:components`: a listed, referred, wildcard, unlisted, local and quoted component, and each malformed
  config. With `:all`: a component of the same file, and no finding for a binding vector, an event, a tag and nested
  data.
- A test for `:nested-props`: a named and an unnamed prop, a `:style` and another nested prop inside one.
- A test for `merge-props` in an element.
- A test for `str`: one literal, joined literals, a token as a part and as a fallback, a local, and a local named `str`.
- A test for a fallback on and off the list, nested, missing and empty, and for a string with more than one part.
- The examples of the rule doc run as tests.

## Implementation

1. The rule, the config key, the tests and the rule doc.
2. A release.

## Revisit when

- An audit finds more than 10 raw values in one place that is still not checked.
- A report shows a data map that the rule reads as a style.

## More Information

- [ADR 0019](0019-allow-listed-values-for-style-properties.md)
- [`docs/rules/style-values.md`](../rules/style-values.md)
- [`src/cljs_patrol/groups/style_values.clj`](../../src/cljs_patrol/groups/style_values.clj)
- Component wildcard precedent: [`docs/rules/a11y.md`](../rules/a11y.md)
