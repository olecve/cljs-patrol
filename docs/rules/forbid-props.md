# Forbid props rules

The rules of the `forbid-props` group: what each one flags and what it deliberately leaves alone. Each rule carries the
key that the baseline uses, and its [tier](../severity.md#tiers).

[← all rule groups](../rules.md) · [← back to the README](../../README.md)

Run this group alone with `--only forbid-props`. It does nothing until `:forbid-props` is set in
`.cljs-patrol/config.edn`; see [Forbid props options](#forbid-props-options). The examples below run under the config
shown there.

The group reads the value of a [data `def`](../rules.md#data-defs), such as a Malli schema, as data, not as markup.

## Rules

### Forbidden prop

`forbidden-prop` · default `:error` · key `:forbid-props/forbidden-prop` · deprecations · config
[`:forbid-props`](#forbid-props-options) — A prop the config forbids on this element or component. The finding gives the
entry's message.

```clojure
;; flagged
(defn save-button [allowed? on-save]
  [:button {:aria-disabled (not allowed?)
            :on-click #(when allowed? (on-save))
            :type "button"}
   "Save"])

;; on a component
(defn comment-button []
  [button/button {:aria-disabled true
                  :on-click nil}
   "Comment"])

;; fix
(defn save-button [allowed? on-save]
  [:button {:disabled (not allowed?)
            :on-click on-save
            :type "button"}
   "Save"])
```

**Left alone:**

```clojure
(defn option [disabled label]
  [:div {:aria-disabled (when disabled "true")
         :role "option"}
   label])

(defn link [label]
  [:a {:aria-disabled true
       :role "link"}
   label])

(defn idle-button [label]
  [:button {:aria-disabled false}
   label])

(defn built-button [attrs label]
  [:button (merge attrs {:aria-disabled true})
   label])

;; a Malli entry in a data def
(def button-props-schema
  [:map [:button {:aria-disabled true} :boolean]])
```

The native target can enforce the `:tab-index` spelling without changing component props:

```clojure
;; config {:forbid-props [{:prop :tabIndex :disallowed-for :native :message "Use :tab-index."} {:prop :tabindex :disallowed-for :native :message "Use :tab-index."}]}

;; flagged: native HTML
(defn help [] [:button {:tabIndex -1} "Help"])

;; native SVG
(defn icon [] [:svg [:circle {:tabindex 0 :r 4}]])

;; fix
(defn help [] [:button {:tab-index -1} "Help"])
```

**Left alone:**

```clojure
;; config {:forbid-props [{:prop :tabIndex :disallowed-for :native :message "Use :tab-index."} {:prop :tabindex :disallowed-for :native :message "Use :tab-index."}]}

;; left alone: component props
(defn help [] [button/button {:tabIndex -1} "Help"])

;; adapted React component
(def adapted (reagent.core/adapt-react-class MenuItem))

(defn help [] [adapted {:tabIndex -1} "Help"])

;; React interop
(defn help [] [:> MenuItem {:tabindex 0} "Help"])
```

<details>
<summary>Details</summary>

The rule reads every Hiccup vector whose head is a recognized HTML or SVG tag, such as `:button` or `:button.primary`,
or a component the file's aliases and refers resolve, such as `button/button` for `app.ui.button/button`. A keyword that
names no recognized tag, as in a Malli schema, is not an element. Neither is a re-frame event or subscription vector
whose id happens to name one: an argument of `dispatch`, `subscribe`, `reg-event-*` or `reg-sub`, in a `(…)` or a
`#(…)`, a vector after a `:dispatch`-like key in an effect map or an fx tuple, and an fx tuple itself, `[:track {…}]` in
`{:fx [[:track {…}]]}`. An event vector built elsewhere and passed in by name,
`(let [e [:select {…}]] (rf/dispatch e))`, is read as Hiccup, and such a rare case goes in the baseline. A vector in the
value of a [data `def`](../rules.md#data-defs) is not an element either. A local component is unknown, one that shadows
a referred component included, and so is a component rendered through `[:> Comp …]` interop, which no entry can name.
The `:native` target leaves every component alone.

The `:native` target covers keyword heads in the group's HTML and SVG tag list, except `:map`, `:search`, `:filter`,
`:image`, `:desc` and `:set`. These names can also identify data, so the rule leaves them alone, including inside SVG
elements. SVG tags that the group's tag list does not know are not native for this group. Examples include
`feTurbulence`, `feImage`, `switch`, `view` and `mpath`. The group refuses a config that names an excluded or unknown
tag. String heads are left alone. The shared tag reader stops at the first class or id marker. Thus `:div.x>button`
matches `:div`, while `:div>button` is not a recognized tag.

A prop counts when the element's props are a literal map, or a symbol bound to one, and the prop's value reaches the
element. Reagent drops a prop whose value is `false` or `nil`, so `{:aria-disabled false}` is left alone, and so is a
reader conditional whose every branch is one. In `.cljc` files, only the selected branch's value matters. Props built by
a call are read when every part of it is: `(assoc {:type "button"} :aria-disabled true)` sets the prop and is reported.
Props built on a map the file cannot see, `(merge attrs {…})` or `(assoc attrs …)`, are not read, so a prop in them is
never reported.

The example config forbids `:aria-disabled` on buttons, a pattern coding agents copy from blog posts to keep a disabled
button focusable for a tooltip. On a native button it only announces the state: click, Enter and Space still fire, so
every handler has to guard itself, and a disabled look needs extra CSS. Native `:disabled` does both. When the reason
must stay reachable by keyboard, a focusable wrapper carries it:
`[app.components/blocked-action {:reason "…"} [button/button {:disabled true} "Comment"]]`. Elements with no `disabled`
attribute, `:a` and a `:div` with `role="option"`, keep `aria-disabled`, and the config does not name them. A case that
needs it on a button anyway, one that turns busy while it has focus, goes in the [baseline](../baseline.md).

</details>

## Forbid props options

The group reads `:forbid-props` from `.cljs-patrol/config.edn`, a vector of entries, and does nothing until it is set.
The examples on this page run under this config:

```clojure
{:forbid-props
 [{:prop :aria-disabled
   :disallowed-for #{:button app.ui.button/button}
   :message "Use :disabled. When the reason must stay reachable by keyboard, wrap the button in app.components/blocked-action."}]}
```

For a native DOM spelling policy, use both entries:

```clojure
{:forbid-props
 [{:prop :tabIndex :disallowed-for :native :message "Use :tab-index."}
  {:prop :tabindex :disallowed-for :native :message "Use :tab-index."}]}
```

If an element has several spellings, keep one `:tab-index` with the intended value. Remove the other spellings.

Each entry is a prop keyword, forbidden on every element and component, or a map:

- `:prop` — the prop, a keyword as written in the props map.
- `:disallowed-for` — the tags and components the prop is forbidden on: HTML and SVG tag keywords such as `:button`,
  with no class or id, and fully qualified component symbols such as `app.ui.button/button`. Use `:native` instead of a
  collection to forbid the prop on all recognized native HTML and SVG tags, and on no component or fragment.
- `:allowed-for` — the tags and components the prop is allowed on; it is forbidden on every other. An entry takes one of
  the two at most, and with neither the prop is forbidden everywhere.
- `:message` — what the finding says: why the prop is forbidden and what to use instead. Without it the finding names
  the prop and the element.

An entry of another shape, such as a prop that is not a keyword, an unknown key, both `:allowed-for` and
`:disallowed-for`, a tag HTML does not have, such as a typo or a custom element, or a prop another entry already names,
stops the run with a message that names it.

The shape follows ESLint's
[`react/forbid-dom-props`](https://github.com/jsx-eslint/eslint-plugin-react/blob/master/docs/rules/forbid-dom-props.md)
and
[`react/forbid-component-props`](https://github.com/jsx-eslint/eslint-plugin-react/blob/master/docs/rules/forbid-component-props.md),
as one rule: Hiccup writes a tag and a component the same way.

Set levels with [`:rules` and `:fail-level`](../severity.md#levels-and-fail-level). The current level depends on the
configuration; `--list-rules` shows it beside the default.

## Deprecated settings

`--fail-on` and `:disabled-rules` still work with a warning. Use [rule levels](../severity.md#deprecated-settings) for
new configuration.
