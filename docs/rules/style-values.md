# Style values rules

The rules of the `style-values` group: what each one flags and what it deliberately leaves alone. Each rule carries the
key that the baseline uses, and its [tier](../severity.md#tiers).

[← all rule groups](../rules.md) · [← back to the README](../../README.md)

Run this group alone with `--only style-values`. It does nothing until `:style-values` is set in
`.cljs-patrol/config.edn`; see [Style values options](#style-values-options).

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

## Style values options

The group reads `:style-values` from `.cljs-patrol/config.edn`, a vector of maps, and does nothing until it is set.

```clojure
{:style-values
 [{:properties #{:opacity}
   :allow #{0 1 app.tokens/opacity-50}
   :message "Use an app.tokens/opacity-* token."}]}
```

Every entry requires all three keys:

- `:properties` — a non-empty set of keywords without a namespace, such as `:opacity`, `:border-radius` or
  `:--card-radius`. A keyword or string property key matches by name, with case preserved.
- `:allow` — a set of numbers, strings and symbols with a namespace. An empty set reports every checked value.
- `:message` — a non-blank string, used as the finding's hint.

Any other shape stops the run with a message that names it: a list instead of the vector, an entry that is not a map, an
unknown or missing key, a namespaced property keyword, a symbol without a namespace, or a property named in two entries.

The group reads `.cljs` and the `:cljs` view of `.cljc`. It checks only top-level forms whose head resolves to
`spade.core/defclass`, `defattrs`, `defglobal` or `defkeyframes`, and only the literal maps that the shared style-map
reader collects directly in those forms and their nested selector vectors.

Numbers compare by their written text; strings by content; keywords by name. A number on the allow list uses its printed
text: `1` allows `1` and `"1"`, but does not allow `1.0`. Text is trimmed after removing a trailing `!important`, in any
case, with or without a preceding space. A string with several parts is compared as a whole. So is a `var(…)` string:
put `"var(--panel-shown, 0)"` on the list to allow it.

A symbol written with a namespace is checked when its namespace is a declared alias or contains a dot. Aliases resolve
to their full namespaces; dotted namespaces are taken as written. An unlisted token of another family is reported.

The rule follows result positions of core `if`, `if-not`, `when`, `when-not`, `case` and `cond`, to any depth, only when
written with their core names. It reads both results of `if` and `if-not`, the last body form of `when` and `when-not`,
and clause results and the `case` default. Tests and case constants are left alone. A local named `when` or a renamed
core macro is left alone.

**Left alone:**

- Hiccup `:style` maps, `def` maps, data maps, and maps inside calls such as `at-media`, `merge` or `if`.
- Symbols without a namespace, including locals, referred tokens and definitions of the same file.
- Symbols whose namespace has no dot and is not a declared alias.
- `nil`, booleans, collections and calls other than the listed core branches, such as `(str "4px")`.
- Declarations and values with metadata, such as `^:generated (defclass …)` or `{:opacity ^number (when shown? 0.5)}`.
- A branch form in a `defglobal` whose first selector calls the same core macro, such as
  `[(when dark? :body) {:opacity (when shown? 0.5)}]`.
- Properties with no config entry, and Garden `.clj` files.

Use `--baseline-write` to record existing findings and `--baseline` to block new values. The identity holds the file,
top-level form name, selector heads along the nesting path, property and written value text. Moving a line or changing
another value in the same block keeps it. Equal values of the same property under the same selector of one form share an
identity. See [Baseline](../baseline.md#setup).

Set levels with [`:rules` and `:fail-level`](../severity.md#levels-and-fail-level). The default is `:warning` in the
`cleanup` tier. `--list-rules` shows the current level beside the default.
