# Style values rules

The rules of the `style-values` group: what each one flags and what it deliberately leaves alone. Each rule carries the
key that the baseline uses, and its [tier](../severity.md#tiers).

[← all rule groups](../rules.md) · [← back to the README](../../README.md)

Run this group alone with `--only style-values`. `unlisted-style-value` does nothing until `:style-values` is set in
`.cljs-patrol/config.edn`; see [Style values options](#style-values-options). `comma-joined-value` and
`str-joined-value` need no config.

## Rules

### Unlisted style value

`unlisted-style-value` · default `:warning` · key `:style-values/unlisted-style-value` · cleanup · config
[`:style-values`](#style-values-options) — A value of a configured style property that is not on its allow list.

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

;; a step of a thread
(defclass latch-tone [latched?]
  (cond-> {:display :flex}
    latched? (assoc :opacity "0.45")))

;; the body of a media query
(defclass glow-tone []
  (at-media {:prefers-reduced-motion :reduce}
            {:opacity 0.6}))

;; a shared style, reported at the def
(def bare-lever
  (list {:cursor :pointer}
        [:&:disabled {:opacity 0.5}]))
(defclass lever-tone []
  bare-lever)

;; a Hiccup :style map
[:span {:style {:opacity 0.6}} label]

;; a merged props map
[:span (reagent.core/merge-props props {:style {:opacity 0.2}})]

;; a string built by a call
(defclass echo-tone []
  {:opacity (str "0." 5)})

;; an element of a vector
(defclass tray-tone [dimmed?]
  {:opacity [[(if dimmed? 0.3 1)]]})

;; a variable with a fallback that is not on the list
(defclass panel-tone []
  {:opacity "var(--panel-shown, 0.3)"})

;; a variable, reported at the place that sets it
(defclass shelf-tone []
  {"--shelf-shown" 0.3}
  [:a {:opacity "var(--shelf-shown)"}])

;; a variable that nothing sets
(defclass hatch-tone []
  {:opacity "var(--hatch-shown)"})

;; a def, reported at the def
(def ^:private hushed 0.3)
(defclass hush-tone []
  {:opacity hushed})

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

;; a variable with a fallback on the list
(defclass panel-tone []
  {:opacity "var(--panel-shown, 0)"})

;; a variable that gets only values on the list
(defclass shelf-tone [shown?]
  {"--shelf-shown" (if shown? app.tokens/opacity-50 0)}
  [:a {:opacity "var(--shelf-shown)"}])

;; another name for a token on the list
(def half-shown app.tokens/opacity-50)
(defclass porch-tone []
  {:opacity example.core/half-shown})

;; text joined with a local
(defclass scale-tone [level]
  {:opacity (str "0." level)})

;; a data map
(def gauge-options {:series [{:opacity 0.5}]})

;; a property with no entry
(defclass plaque-tone []
  {:border-radius "4px"})
```

### Comma-joined value

`comma-joined-value` · default `:error` · key `:style-values/comma-joined-value` · bugs — A flat vector as the value of
a property that takes its values with spaces.

```clojure
;; flagged
(defclass crate-shape []
  {:padding ["8px" "16px"]})

;; fix
(defclass crate-shape []
  {:padding [["8px" "16px"]]})
```

**Left alone:**

```clojure
;; a property that takes commas
(defclass crate-text []
  {:font-family ["Lato" :sans-serif]})

;; one element
(defclass crate-edge []
  {:margin [0]})
```

<details>
<summary>Details</summary>

Garden joins the elements of a vector with commas, and those of a vector inside it with spaces. So `["8px" "16px"]`
gives `padding: 8px, 16px`, which the browser drops without a message.

The rule checks the properties that can take more than one value and never take commas, such as `border`,
`border-radius`, `flex`, `gap`, `grid-template-columns`, `inset`, `margin`, `outline`, `padding` and `transform`. It
reads Spade styles, the branches and `merge` calls in them, and the shared styles that they use.

A CSS variable is checked when a property in [`:style-values`](#style-values-options) reads it.

</details>

### Str-joined value

`str-joined-value` · default `:warning` · key `:style-values/str-joined-value` · cleanup — A `str` call that joins
several values with spaces, in a Spade style.

```clojure
;; flagged
(defclass crate-frame []
  {:border (str "1px solid " tokens/ink)})

;; fix
(defclass crate-frame []
  {:border [["1px" :solid tokens/ink]]})
```

**Left alone:**

```clojure
;; one value
(defclass crate-edge [size]
  {:padding (str size "px")})

;; spaces inside parentheses
(defclass crate-edge [size]
  {:margin (str "calc(" size " - 4px)")})

;; a props map or an inline :style, which Garden does not read
(defn crate [size]
  [:div {:style {:margin (str size " 0")}}])
```

<details>
<summary>Details</summary>

A space in the text of a `str` call is easy to miss. `(str "2px solid" tokens/ink)` gives `2px solidvar(--ink)`, and the
browser drops the value without a message. In a Garden vector, Garden puts the spaces in.

The rule checks the same properties as [`comma-joined-value`](#comma-joined-value). It reads the values of Spade styles
and the branches and `merge` calls in them. It does not read a shared style in a `def`, since a props map can use it
too, and it does not read a `str` call inside a vector. A value that ends with `!important` is left alone, since a
Garden vector cannot write it.

To check only some properties, list them in [`:str-joined-value`](#str-joined-value-option).

</details>

## Style values options

`unlisted-style-value` reads `:style-values` from `.cljs-patrol/config.edn`, a vector of maps, and does nothing until it
is set. To also set [`:str-joined-value`](#str-joined-value-option), write a map with the entries under `:entries`.

```clojure
{:style-values
 [{:properties #{:opacity}
   :allow #{0 1 app.tokens/opacity-50}
   :message "Use an app.tokens/opacity-* token."}]}
```

Every entry requires `:properties`, `:allow` and `:message`:

- `:properties` — a non-empty set of keywords without a namespace, such as `:opacity`, `:border-radius` or
  `:--card-radius`. A keyword or string property key matches by name, with case preserved.
- `:allow` — a set of numbers, strings and symbols with a namespace. `app.button-theme/*` allows every token of that
  namespace, and not of its child namespaces, for a family of tokens such as the shadows of each button. An empty set
  reports every checked value that `:allow-under` does not allow.
- `:message` — a non-blank string, used as the finding's hint.
- `:components` — optional. The components whose own props the entry also checks, for a component that passes a prop
  such as `:opacity` to its style. Either a non-empty set of symbols with a namespace, where `app.glyphs/*` names every
  component of a namespace, or `:all` for every component. With a set, a component in a data vector is checked too.
- `:nested-props` — optional. A non-empty set of keywords without a namespace: the props that hold a props map for
  another component, such as `:icon-props`. They are checked on every element, to any depth.

```clojure
;; config {:style-values [{:properties #{:opacity} :allow #{0 1} :components :all :nested-props #{:icon-props} :message "Use an app.tokens/opacity-* token."}]}

;; flagged: a prop of a component
[app.glyphs/spinner {:opacity 0.45}]

;; flagged: a nested props map
[app.glyphs/item {:icon-props {:opacity 0.2}}]

;; left alone: a nested map that the config does not name
[app.glyphs/chart {:options {:opacity 0.2}}]
```

- `:allow-under` — optional. A non-empty map from a non-empty set of selectors, keywords without a namespace or strings,
  to a non-empty set of values like those of `:allow`. The values are also allowed at any depth below a Spade selector
  vector whose every selector is in the set. `:&:focus` and `"&:focus"` are the same selector, and equal sets add their
  values up. A vector names no selector here when a form after its selectors is not a map or a vector, such as a call, a
  symbol or metadata, when a call such as `assoc`, `merge` or a step of `->` changes or reads it or a vector around it,
  or when it is in a `def`, which a use can change. A variable or a `def` gets the values where a style reads it. Hiccup
  tags and props are not selectors.

```clojure
;; config {:style-values [{:properties #{:box-shadow} :allow #{app.tokens/shadow-s} :allow-under {#{:&:focus :&:focus-visible} #{"none"}} :message "Use an app.tokens/shadow-* token."}]}

;; left alone: a focus reset
(defclass field []
  [:&
   [:&:focus-visible
    {:box-shadow :none}]])

;; flagged: none outside a focus selector
(defclass card []
  {:box-shadow :none})

;; flagged: a head that names another selector too
(defclass link []
  [:&:focus :&:hover
   {:box-shadow :none}])
```

- `:skip-parts` — optional. A non-empty set of words, strings without whitespace, commas or parentheses. A written value
  with one of the words as a whole part, in any case, is left alone, and its variables are not followed, so no rule
  checks their values. A written value is a number, a string or keyword of only ASCII letters, digits, spaces and
  `.-#%(),`, or a Garden vector of only such forms, also in a branch or as the value of a variable or a `def`. Other
  characters, such as an escape, a comment or `!important`, can change where a part starts, and a `str` call, a token or
  a local can hold any text, so such a value stays checked. A part is text between spaces or Garden separators, outside
  parentheses, so `"red,inset"` and `"blur(0 inset 0)"` do not count. Use it for a value that no token covers, such as
  an inset ring. [`comma-joined-value`](#comma-joined-value) and [`str-joined-value`](#str-joined-value) still check the
  value itself.

```clojure
;; config {:style-values [{:properties #{:box-shadow} :allow #{"none" app.tokens/shadow-s} :skip-parts #{"inset"} :message "Use an app.tokens/shadow-* token."}]}

;; left alone: an inset ring
(defclass chip []
  {:box-shadow "inset 0 0 0 1px var(--chip-ring-color)"})

;; flagged: a raw outer shadow
(defclass card []
  {:box-shadow "0 2px 4px rgba(0,0,0,0.1)"})
```

Any other shape stops the run with a message that names it: a list instead of the vector, an entry that is not a map, an
unknown or missing key, a namespaced property keyword, a symbol without a namespace, or a property named in two entries.

The group reads `.cljs` and the `:cljs` view of `.cljc`. It checks a map when the code shows that it is a style:

- **In a Spade declaration**: a top-level form whose head resolves to `spade.core/defclass`, `defattrs`, `defglobal` or
  `defkeyframes`. The rule reads its maps and nested selector vectors, and follows core `merge`, `list`, `assoc`, `->`
  and `cond->` with `assoc` and `merge` steps, `reagent.core/merge-props`, the branch forms below, and `at-media`,
  `at-supports` and `at-container`. It does not read a media query, a `cond->` test or any other call.
- **In a shared style**: a `def` whose name stands in a style position, in the same file or in another file of the run.
  The finding is at the `def`, once. A `def` that no style uses is data.
- **In the `:style` prop** of a Hiccup element, with the same forms.
- **In the props** that `:components` and `:nested-props` name.

Numbers compare by their written text; strings by content; keywords by name. A number on the allow list uses its printed
text: `1` allows `1` and `"1"`, but does not allow `1.0`. Text is trimmed after removing a trailing `!important`, in any
case, with or without a preceding space. A string passes when its whole text is on the list, or when each part is.
Whitespace outside parentheses separates the parts. A part that is one `var(--name, fallback)` call counts as its
fallback, so `0` allows `"var(--panel-shown, 0)"`.

The rule also looks up a variable that a configured property reads, with or without a fallback:

- It checks every value that the files of the run give to the variable, in a Spade declaration, a `def` or a `:style`
  prop. The list is that of the property that reads the variable. The finding is at the place that sets the variable,
  and its property is the variable. A `def` counts also when no style uses it, since such a key has no other meaning.
  All source directories of the run count together.
- A value can be another variable, and the rule follows that one too. A value that is not known here, such as a local,
  is left alone.
- A variable that is one part of a value with more than one part is not followed when raw text is among the parts, in a
  part or in a fallback, also the fallback of the variable itself. In the shadow `"inset 0 0 0 1px var(--ring)"`, the
  value is reported where it is written, and `--ring` is left alone, since it can hold a value of another kind, such as
  a color. In `"var(--corner) var(--corner) 0 0"` with `0` on the list, no part is raw, so the rule follows `--corner`.
  Each element of a Garden vector is a value of its own here, so in `[[0 0 "var(--ink)"]]` the rule still follows
  `--ink`.
- A variable without a fallback that no file of the run sets is reported where the property reads it.
- The list can name a variable as written, such as `"var(--page-shown)"`, for one that code outside the run sets. The
  rule does not look up such a variable.

The text of a core `str` call is checked in the same way. A token in it counts as that token when it is a full part or a
full fallback. Text joined with a local, a call or a token, such as `(str size "px")`, is left alone.

In a Spade style, the elements of a vector are checked one by one, so `[["5px" 0]]` is reported for `"5px"`.
[`comma-joined-value`](#comma-joined-value) checks how Garden joins them. A vector in a props map or an inline `:style`
is left alone, since Garden does not read it.

A symbol without a namespace that is the whole value is looked up as a `def` of the run, in its own namespace or through
a `:refer`. The rule checks the values that the `def` gives, in the same way as those of a variable, and reports them at
the `def` with its name as the property. A `def` of a listed token passes. A vector in the value of the `def` is left
alone, since a props map can use it as data. A symbol that names a parameter of the declaration, a local of the Hiccup
props, no `def` of the run, or more than one, is left alone. So is a symbol that is one part of a value, in a `str` call
or a Garden vector, since they can print the value in another way.

A symbol written with a namespace is checked when its namespace is a declared alias or contains a dot. Aliases resolve
to their full namespaces; dotted namespaces are taken as written. An unlisted token of another family is reported. A
token passes when its `def` in the files of the run only gives another name to a token on the list, directly or through
other such names. A `def` of a raw value or of another token does not make it pass.

The rule follows result positions of core `if`, `if-not`, `when`, `when-not`, `case` and `cond`, to any depth, only when
written with their core names. It reads both results of `if` and `if-not`, the last body form of `when` and `when-not`,
and clause results and the `case` default. Tests and case constants are left alone. A local named `when` or a renamed
core macro is left alone.

**Left alone:**

- Data maps, a `def` that no style uses, and maps inside calls that are not named above. A CSS variable in such a `def`
  is still checked when a configured property reads it.
- Props that `:components` and `:nested-props` do not name, such as the `:options` of a chart.
- Symbols without a namespace that name a parameter, a local or no `def` of the run, or that are one part of a value.
- Symbols whose namespace has no dot and is not a declared alias.
- `nil`, booleans, maps, sets and calls other than the listed core branches and `str`.
- Declarations and values with metadata, such as `^:generated (defclass …)` or `{:opacity ^number (when shown? 0.5)}`.
- A call in the first block of a `defglobal`, such as `(defglobal page [:body (merge {:opacity 0.5})])`.
- Properties with no config entry, and Garden `.clj` files.

Use `--baseline-write` to record existing findings and `--baseline` to block new values. The identity holds the file,
top-level form name, selector heads along the nesting path, property and written value text. Moving a line or changing
another value in the same block keeps it. Equal values of the same property under the same selector of one form share an
identity. See [Baseline](../baseline.md#setup).

Set levels with [`:rules` and `:fail-level`](../severity.md#levels-and-fail-level). `--list-rules` shows the current
level beside the default.

### Str-joined value option

`str-joined-value` checks every property that takes spaces. `:properties` limits it to some of them, for a codebase that
moves one property at a time.

```clojure
{:style-values
 {:entries [{:properties #{:opacity}
             :allow #{0 1 app.tokens/opacity-50}
             :message "Use an app.tokens/opacity-* token."}]
  :str-joined-value {:properties #{:border-radius :border-top-left-radius}}}}
```

- `:properties` — a non-empty set of properties that take spaces, such as `:border-radius` or `:padding`. A property
  that takes commas, such as `:font-family`, stops the run.
