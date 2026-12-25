# Reagent rules

The rules of the `reagent` group: what each one flags and what it deliberately leaves alone. Each rule carries the key
that the baseline uses, and its [tier](../severity.md#tiers).

[← all rule groups](../rules.md) · [← back to the README](../../README.md)

Run this group alone with `--only reagent`. The group reads the value of a [data `def`](../rules.md#data-defs), such as
a Malli schema, as data, not as markup.

## Rules

### `defclass` as sole attr

`defclass-as-sole-attr` · default `:warning` · key `:reagent/defclass-as-sole-attr` · deprecations — A `defclass` only
ever used as the whole props map, which `defattrs` says directly.

```clojure
;; flagged
(defclass row-style []
  {:display :flex})

(defn row [] [:div {:class (row-style)}])

;; fix
(defattrs row-attrs []
  {:display :flex})

(defn row [] [:div (row-attrs)])
```

**Left alone:**

```clojure
;; carries other props
(defclass row-style []
  {:display :flex})

(defn row [on-select] [:div {:class (row-style) :on-click on-select}])

;; merged with other props, or used only inside #_
(defclass card-style []
  {:padding "8px"})

(defn card [props] [:div (merge {:class (card-style)} props)])

(defn old-card [] #_[:div {:class (card-style)}])

;; in a #js object, which takes the class string
(defclass mark-style []
  {:background :yellow})

(defn mark [from to] (.inline Decoration from to #js {:class (mark-style)}))
```

<details>
<summary>Details</summary>

A use is the whole props map when the call is the only value of `:class` in a map with no other keys, and nothing
changes or merges that map. `merge`, `into`, `assoc` and the other core functions that
[`defattrs-as-data`](spade.md#defattrs-as-data) reads change or merge it, and so does `reagent.core/merge-props`. A map
under a tag does not count: a tag reader may need the literal map, as `#js` does, and the rule cannot tell what a custom
reader accepts. A use inside a `#_` form does not count, but the rule needs at least one use outside `#_`.

</details>

### `defclass` in props slot

`defclass-in-props-slot` · default `:warning` · key `:reagent/defclass-in-props-slot` · bugs — A `defclass` call where
an element takes its props map.

```clojure
;; flagged
(defclass row-style []
  {:display :flex})

(defn row [items]
  [:div (row-style)
   items])

;; fix
(defn row [items]
  [:div {:class (row-style)}
   items])
```

**Left alone:**

```clojure
;; a defattrs, which returns the props map
(defattrs row-attrs []
  {:display :flex})

(defn row [items]
  [:div (row-attrs)
   items])

;; the first argument of a component, which may take a class name
(defn row [items]
  [row-layout (row-style)
   items])

;; wrapped in a condition, or a local with the same name
(defn row [items wide?]
  [:div (when wide? (row-style))
   items])
```

<details>
<summary>Details</summary>

A `defclass` returns a class name. Reagent renders a string in the props slot as a text child, so the page shows the
class name and the element gets no style. The rule reports a call to a known `defclass` that is the form right after an
HTML tag keyword, such as `:div`, `:span.title` or `:<>`. A vector that a re-frame call or effect takes, such as
`(dispatch [:select (row-style)])`, is not an element. A call inside a reader conditional, `#_` form, quote or style
declaration is left alone. A name with both a `defclass` and a `defattrs` is left alone. A declaration that never runs,
under `#_`, in a `(comment …)` form or quoted, is not counted. Each call is its own finding, keyed by its element, so a
new one is not hidden by a baseline entry for an older one.

</details>

### `defattrs` in class

`defattrs-in-class` · default `:warning` · key `:reagent/defattrs-in-class` · bugs — A `defattrs` call as the value of
`:class` in the props map of an element.

```clojure
;; flagged
(defattrs row-attrs []
  {:display :flex})

(defn row [items]
  [:div {:class (row-attrs)}
   items])

;; fix
(defn row [items]
  [:div (row-attrs)
   items])
```

When the element has other props, declare the style with `defclass` and keep `{:class (row-style)}`.

**Left alone:**

```clojure
;; in the props map of a component, which may take a props map under :class
(defn row [items]
  [row-layout {:class (row-attrs)}
   items])

;; in a vector of classes
(defn row [items]
  [:div {:class [(row-attrs)]}
   items])

;; in a #js object
(defn mark [from to] (.inline Decoration from to #js {:class (row-attrs)}))
```

<details>
<summary>Details</summary>

A `defattrs` returns a props map, `{:class "…"}`. As the value of `:class`, the map is not a class name, and the element
gets no style. The rule reports a call to a known `defattrs` that is the value of `:class` in the props map of an
element: the map right after an HTML tag keyword, as [`defclass-in-props-slot`](#defclass-in-props-slot) reads it. A
component's props map is left alone, since a component may take a props map under `:class` and merge it. A call that a
local of the same name shadows is left alone too. Each call is its own finding.

</details>

### Redundant `into` around Hiccup

`redundant-into-hiccup` · default `:warning` · key `:reagent/redundant-into-hiccup` · cleanup — An `into` splicing
children that already carry keys.

```clojure
;; flagged
(defn items [xs]
  (into [:ul] (for [x xs] ^{:key (:id x)} [:li (:name x)])))

;; fix
(defn items [xs]
  [:ul (for [x xs] ^{:key (:id x)} [:li (:name x)])])
```

**Left alone:**

```clojure
;; no keys: into is what avoids the warning
(defn nodes [xs] (into [:<>] (map render-node) xs))

;; a Malli schema, not Hiccup
(def schema (into [:enum] sections))
```

<details>
<summary>Details</summary>

An `(into [:tag …] (map …))` or `(into [component …] (for …))` whose mapping body already attaches a `:key` to each
element it produces. React then has the keys it needs without the `into` splicing the elements in as positional
children, so the sequence can sit inside the Hiccup vector: `[:<> (for [x xs] ^{:key x} [item x])]`. A key counts in any
of its three live forms — reader metadata `^{:key k}`, an explicit `(with-meta … {:key k})`, and `:key` in the props map
of an element the body writes out. Three shapes are left alone on purpose:

- **A keyless sequence** — `(into [:<>] (map render) nodes)`. There the `into` is load-bearing: it splices the elements
  in as positional children, which React accepts, where the same sequence inside the vector draws a missing-key warning
- **A vector that is not Hiccup** — the head keyword has to name an HTML/SVG element or the `:<>` fragment.
  `(into [:enum] sections)` is a Malli schema, `(into [:cart] ks)` a re-frame db path; `:map` is excluded from the tag
  set, since `[:map {:closed true} …]` is a schema far more often than it is the HTML `<map>` element
- **A body that derefs** — `(into [:span] (map-indexed (fn [i seg] … @state …) segs))`. Reagent's caveat is a ratom
  deref inside a lazy seq, and the eager `into` is what keeps it out of one

A `:key` in the props of the container being spliced into — `(into [:div {:class c :key k}] children)` — belongs to the
container, not to its children, and is not read as one.

`into`, `for`, `map`, `map-indexed`, `keep`, `keep-indexed`, `fn` and `with-meta` are read only as core's, resolved
through the ns form: a look-alike from another library, such as xforms' `x/into`, or a local of that name is left alone.

</details>

### Empty fragment props

`empty-fragment-props` · default `:warning` · key `:reagent/empty-fragment-props` · cleanup — A fragment written with an
empty `{}` before a vector, string, number or keyword literal.

```clojure
;; flagged
(defn phase-actions []
  [:<> {}
   [edit-controls {:editing? false}]
   [accept-button]])

;; fix
(defn phase-actions []
  [:<>
   [edit-controls {:editing? false}]
   [accept-button]])
```

**Left alone:**

```clojure
;; a real prop
(defn row-group [id item] [:<> {:key id} [row item]])

;; busy-reason may be nil; the map keeps the spinner in the same place
(defn status [busy-reason]
  [:<> {}
   busy-reason
   [spinner]])

;; the map keeps the later child in place when the condition changes
(defn actions [cancel?]
  [:<> {}
   (when cancel? [cancel-button])
   [accept-button]])
```

<details>
<summary>Details</summary>

Why: a fragment takes no props but `:key`, and a keyed fragment writes `{:key k}`. Reagent reads a fragment's second
item as props when it is a map or `nil`, and its children start after that item. An empty `{}` keeps a first child that
may be `nil` in the children. Removing the map moves every later child when the first child switches between `nil` and a
value. React matches children without keys by position, so those children mount again and lose their state.

The rule flags the map only before a vector, string, number or keyword literal. These first children cannot be `nil` or
a props map, so removing the empty map keeps the children in place. Other first children are left alone, even when they
might always return a value.

Left alone:

- a `{}` holding anything, `:key` or otherwise, and a `{}` under metadata
- a first child that is anything other than the four literal kinds above, including a symbol, call, `when`, `if`, deref,
  discard, comment or metadata; these are not skipped or unwrapped to reach a literal
- a written reader conditional in a `.cljs` file
- a fragment with no child after the map
- a fragment that is quoted, discarded, or sits in a style declaration, the ns form or a
  [data `def`](../rules.md#data-defs), such as the Malli entry `[:<> {} :int]`

In a `.cljc` file, the ClojureScript branch is read before the rule runs. A branch that gives a vector, string, number
or keyword is flagged:

```clojure cljc
;; flagged: the cljs branch gives a vector first child
(defn view [] [:<> {} #?(:cljs [notice]) [row]])

;; fix
(defn view [] [:<> #?(:cljs [notice]) [row]])
```

</details>

### Redundant fragment

`redundant-fragment` · default `:warning` · key `:reagent/redundant-fragment` · cleanup — A fragment around a single
element, which the element can stand in for.

```clojure
;; flagged
(defn company-preferences [company]
  [:<>
   [:section.company-preferences
    [settings-form-title "Links to external systems"]
    [links-form company]]])

;; fix
(defn company-preferences [company]
  [:section.company-preferences
   [settings-form-title "Links to external systems"]
   [links-form company]])
```

**Left alone:**

```clojure
;; busy-reason could be a map Reagent reads as props
(defn status [busy-reason] [:<> busy-reason])

;; data into gives more children
(defn table [header rows] (into [:<> [header]] rows))

;; the fragment carries the key
(defn cells [id] [:<> {:key id} [cell id]])
```

<details>
<summary>Details</summary>

Why: a fragment groups several children where only one element may stand. Around a single element it groups nothing, and
the element can stand in its place. ESLint's `react/jsx-no-useless-fragment` reports the same shape in JSX.

Flagged: a `[:<> …]` whose only child is a Hiccup element written out, an HTML tag or a component, under no props map,
standing where its value renders. That is the last form of a function or `defmethod` body, or, when what holds it
renders too, a child of an element, a value in its props map, the last form of a `for` body, or a value a `let`, `when`,
`if`, `cond` or `case` yields. A `#_` form is skipped wherever it sits.

The rule asks for one shape everywhere, even where the fragment changed something. If one branch yields `[:<> [panel]]`
and another a bare `[panel]`, the fragment makes React remount `panel` when the branch changes. Without it, `panel`
keeps its state. Where a remount is wanted, give each branch its own `^{:key …}`, which says so. The same goes for a
fragment inside a JS component that clones its child, such as a Radix `:as-child` trigger: the element itself is what it
expects.

Left alone, since the scan cannot vouch that the element can take the fragment's place:

- a child that is a symbol, a call, a `for` or a `when`, which may yield a map Reagent reads as the fragment's props, or
  no element at all; more than one child; and a child under metadata
- a fragment with props, or handed a key by reader metadata or `with-meta`
- a fragment handed to a call, such as `into`, `conj` or `=`, which may change it or compare it as data, also through a
  `when`, an `if` or an element that holds it; a fragment bound in a `let`; and one that is not the last form of a
  function body
- a vector that is data rather than Hiccup, such as `[:<> [:path :to :key]]`
- a fragment that is quoted, discarded, or sits in a style declaration, the ns form or a
  [data `def`](../rules.md#data-defs)
- a fragment under a function head, a `for`, or a `when`, `if`, `let`, `cond` or `case` yielding it, that resolves
  outside core, Reagent's `with-let` and Rum's `defc`, such as `x/defn` or `x/when`, or a local of that name

</details>

### Inline component

`inline-component` · default `:warning` · key `:reagent/inline-component` · cleanup — A `let` binding whose Hiccup holds
two or more elements with event handlers.

```clojure
;; flagged
(defn settings-form [{:keys [on-cancel on-save]}]
  (let [actions [:div {:class (action-row)}
                 [button {:on-click on-save}
                  "Save"]
                 [button {:on-click on-cancel}
                  "Cancel"]]]
    [:form
     [fields]
     actions]))

;; fix
(defn- form-actions [{:keys [on-cancel on-save]}]
  [:div {:class (action-row)}
   [button {:on-click on-save}
    "Save"]
   [button {:on-click on-cancel}
    "Cancel"]])

(defn settings-form [props]
  [:form
   [fields]
   [form-actions props]])
```

**Left alone:**

```clojure
;; one element with a handler, bound so both branches can show it
(defn run-button [{:keys [busy? on-run]}]
  (let [launcher [button {:disabled busy?
                          :on-click on-run}
                  "Run"]]
    (if busy?
      [tooltip {:content "Wait for the current run"}
       launcher]
      launcher)))

;; one element in a `for` body is one element, however many items the `for` gives
(defn card-list [{:keys [items on-open]}]
  (let [cards [:ul
               (for [item items]
                 ^{:key (:id item)}
                 [card {:item item
                        :on-open on-open}])]]
    [:section cards]))
```

<details>
<summary>Details</summary>

Why: a small element bound in a `let` is often the clearest form, such as one button bound once so two branches can show
it with or without a wrapper. A block of several controls, each with its own handler, is a component written inside
another one. It has no name, props or docstring of its own, cannot be rendered or tested alone, and makes the outer
`let` long. So the rule never flags Hiccup in a `let` as such, only a binding holding several interactive elements.

Flagged: a binding of a `let` or Reagent's `with-let` whose value is Hiccup, a tag, a fragment or a component, also
under a `when`, an `if`, a `cond`, a `case`, a `let`, or a `for` or `map`, holding two or more elements whose attrs have
an unqualified key starting with `:on-` set to no literal, the value itself included. Each element counts once, however
many handlers it has. The hint names the binding and the count.

Only the Hiccup tree is counted, through `^{:key …}` metadata: an element and its children, and what a `when`, an `if`,
a `let`, or a `for` or `map` body yields. A loop body counts once however many items it gives, and an `if`, `cond` or
`case` as its busiest branch, since only one renders. An attrs map, a handler's body and any other call are not read, so
an event vector a handler dispatches, `[::open {:on-confirm f}]`, is no element. Left alone as well: a data vector such
as a re-frame path, a binding that destructures, a value that is any other call, and a `let` that is quoted, discarded,
or sits in a style declaration, the ns form or a [data `def`](../rules.md#data-defs). `let`, `with-let`, `for`, `map`,
and the `when`, `if`, `cond` or `case` a value sits in count only as core's and Reagent's, resolved through the ns form,
so `x/let`, `x/when` or a local `let` is left alone.

</details>

### Inline handler logic

`inline-handler-logic` · default `:warning` · key `:reagent/inline-handler-logic` · cleanup — An inline event handler
with bindings, nested functions, several actions or deep calls.

```clojure
;; flagged
(defn save-button [item]
  [:button {:on-click #(let [id (:id item)]
                         (save id))}
   "Save"])

;; several actions
[:button {:on-click (fn []
                      (save)
                      (close))}
 "Save"]

;; nested function
[:button {:on-click #(swap! state (fn [s]
                                    (assoc s :saved? true)))}
 "Save"]

;; deep calls
[:button {:on-click #(save (prepare (normalize (:id item))))}
 "Save"]

;; fix
(defn save-button [item]
  (let [handle-item-click (fn []
                            (let [id (:id item)]
                              (save id)))]
    [:button {:on-click handle-item-click}
     "Save"]))

;; fix: shared handler
(defn- handle-dialog-click []
  (save)
  (close))

(defn save-button []
  [:button {:on-click handle-dialog-click}
   "Save"])
```

**Left alone:**

```clojure
;; forwards plain values or looks one up
[button {:on-click #(rf/dispatch [::select (:id item)])}
 "Select"]

;; converts an event value
[:select {:on-change #(select-value (keyword (.. % -target -value)))}]

;; leading event methods before one action
[:form {:on-submit (fn [e]
                     (.preventDefault e)
                     (.stopPropagation e)
                     (submit))}]

;; handler named in the component's let
(let [handle-dialog-click (fn []
                            (save)
                            (close))]
  [button {:on-click handle-dialog-click}
   "Save"])

;; event data passed through a local
(let [event [:select {:on-success (fn []
                                    (save)
                                    (close))}]]
  (re-frame.core/dispatch event))

```

<details>
<summary>Details</summary>

Hiccup describes the view. Move behavior to a named handler in the component's `let` or a `defn-`, named
`handle-<thing>-<event>`: for `:on-click`, use `handle-<thing>-click`, replacing `<thing>` with what the handler acts
on.

The rule reads unqualified `:on-*` props on native elements and components through the group's usual props reader. It
checks inline `#(...)` and `(fn ...)` literals, every arity, for `let`, `when-let`, `if-let`, `when-some`, `if-some`,
`letfn`, Reagent's `with-let`, a nested function, more than one body form, or calls nested more than three deep. Binding
and function heads resolve through the namespace's aliases and refers. Vectors and maps preserve call depth; `do`
exposes its body without adding a call level. Leading `(.preventDefault e)` and `(.stopPropagation e)` calls on a symbol
do not count toward the body-form limit, and still leave room for only one action. Other methods and trailing event
methods count as body forms. Discarded forms (`#_`) and `(comment ...)` blocks inside the handler count as neither body
forms nor calls.

Named handlers and handlers bound outside the props map are left alone, as are data vectors, binding and parameter
vectors, quoted and discarded code, comment blocks and style declarations. Both `'...` and `(quote ...)` keep Hiccup as
data. A vector bound to a simple local in `let`, `when-let`, `if-let`, `when-some`, `if-some` or Reagent's `with-let` is
data when it has at least one use and every use supplies a re-frame argument or recognized event effect slot. Rendering,
returning or passing the local to another call keeps its findings. Destructured bindings and aliases through another
local are not followed. A props map bound in a `let` is checked at its Hiccup use, once per use. Three call levels allow
common event-value conversions; a fourth level asks for a name that explains the transformation.

Baseline identities use the full normalized handler source, so formatting preserves an identity and changes beyond the
first 120 characters still distinguish handlers.

</details>

### Discarded Hiccup

`discarded-hiccup` · default `:error` · key `:reagent/discarded-hiccup` · bugs — Hiccup written in a body before its
last form, which is built and dropped.

```clojure
;; flagged
(defn status [saved?]
  (when saved?
    [:span "Saved"]
    [:span "Just now"]))

;; fix
(defn status [saved?]
  (when saved?
    [:<>
     [:span "Saved"]
     [:span "Just now"]]))
```

**Left alone:**

```clojure
;; a side effect before the returned element
(defn status [saved?]
  (when saved?
    (js/console.log "saved")
    [:span "Saved"]))

;; a branch, not a body
(defn status [saved?]
  (if saved?
    [:span "Saved"]
    [:span "Unsaved"]))
```

<details>
<summary>Details</summary>

A `when`, `let` or function body returns its last form, and every form before it runs only for its side effects. A
Hiccup vector has none, so one written there renders nothing and no error says so. It is usually two siblings written
where a parent or a fragment was meant.

The bodies read are those of `when`, `when-not`, `when-let`, `when-some`, `when-first`, `let`, `letfn`, `loop`, `do`,
`binding`, `with-redefs`, Reagent's `with-let` (whose closing `(finally …)` runs on unmount and is no result), and the
functions of `defn`, `defn-`, `defmethod`, `fn` and Rum's `defc`, every arity. Each head is resolved through the ns
form, written bare, referred or through an alias. A look-alike from another library, such as Schema's `defn` with a
`:- [schema]` return, writes forms of its own before the body and is not read, nor is a bare core name the ns form
excludes or a local binding shadows. Hiccup is a vector headed by an HTML tag, the fragment or any symbol, taken as a
component; a data vector such as `[:db :path]` or `[:dispatch x]` is not. A `#_` form is skipped, and quoted code,
`(comment …)` blocks, Spade declarations, the ns form and the value of a [data `def`](../rules.md#data-defs) are not
read.

</details>

### Remounting branch

`remounting-branch` · default `:warning` · key `:reagent/remounting-branch` · bugs — A condition that wraps a focusable
child in one branch and renders it bare in the other, so the child mounts again and drops keyboard focus when the
condition flips.

```clojure
;; flagged
(defn launcher [blocked? reason]
  (let [launch-button [:button {:on-click launch
                                :type "button"}
                       "Launch"]]
    (if blocked?
      [tooltip {:content reason} launch-button]
      launch-button)))

;; fix
(defn launcher [blocked? reason]
  [tooltip {:content (when blocked? reason)}
   [:button {:on-click launch
             :type "button"}
    "Launch"]])
```

The fix holds only when the wrapper keeps the same element tree whatever its content. A tooltip that returns its child
bare when its content is blank moves the child again when the content toggles, and focus is lost the same way. Use a
wrapper whose trigger always renders inside it, or keep the condition inside the wrapper's own content.

**Left alone:**

```clojure
;; text takes no focus
(defn status [saved?]
  (if saved?
    [:strong "Saved"]
    "Saved"))

;; the branches render different content
(defn rows [loading? items]
  (if loading?
    [spinner]
    [table items]))

;; a parameter may be text or data
(defn launcher [blocked? reason child]
  (if blocked?
    [tooltip {:content reason} child]
    child))

;; a link or a button, which no one tag can replace
(defn action [href on-click label]
  (if href
    [:a {:href href} label]
    [:button {:on-click on-click
              :type "button"}
     label]))
```

<details>
<summary>Details</summary>

React keeps an element mounted only while it stays at the same place in the tree under the same parent. A branch that
wraps a child the other branch renders bare moves the child to another place when the condition flips, so React unmounts
it and mounts a new one. The element that had keyboard focus is gone, and focus falls to the page.

The forms read are `if`, `if-not`, `if-let` and `if-some` with both branches, standing where their value renders: the
last form of a component, a child of an element, a value in its props map, the last form of a `for` body or a `map`
function, or a branch of a form that renders. An `if` in an anonymous `fn` that sits in a map, such as a handler, or is
handed to any other call is not rendered and is left alone; the `:reagent-render` or `:render` of a class component
renders. The child is reported when it can hold keyboard focus: its Hiccup holds an element that takes focus as the a11y
group reads it, through a control's tag, an `:a` with an `:href` or a `:tab-index`, or a component given an `:on-*`
handler. A component alias of the a11y group is not read here. The child may be an element, a `when`, `if` or `let` that
yields one, or a symbol that a binding around it gives such Hiccup, the same binding in both branches. Only the Hiccup
tree is read, an element's children and what a `when`, `if`, `let`, `for` or `map` yields, so a props map or the
arguments of a call add nothing, and an element whose props this cannot read is left alone, since they may disable it. A
component without a handler may keep state, but the rule cannot tell, so it is left alone, and so is a parameter or any
other call, which may be text or data. When the wrapper holds other children too, the hint asks for the same elements in
the same order in both branches, since React matches children by their place.

Not read: a fragment as the wrapper, which React unwraps in some places and not others; a focusable element whose tag
changes between the branches; the same child under two different wrappers; a `[:> Component …]` interop wrapper; a
`cond` or `case`; an `if` bound in a `let` and rendered through its name; a branch under `^{:key …}` metadata; and
quoted code, `#_` forms, `(comment …)` blocks and Spade declarations.

</details>

### Controlled input dispatch

`controlled-input-dispatch` · default `:warning` · key `:reagent/controlled-input-dispatch` · bugs — A controlled text
input that dispatches an asynchronous re-frame event on change can lose characters during CJK IME composition.

```clojure
;; flagged
(defn notes [text]
  [:textarea {:value text
              :on-change #(rf/dispatch [::set-text (.. % -target -value)])}])

;; through a same-file helper
(defn save-text! [event]
  (rf/dispatch [::set-text (.. event -target -value)]))

(defn notes [text]
  [:input {:value text :on-change (fn [event] (save-text! event))}])

;; fix
(ns demo.notes
  (:require [reagent.core :as r]
            [re-frame.core :as rf]))
(defn notes [initial-text]
  (let [draft (r/atom initial-text)]
    (fn []
      [:textarea {:value @draft
                  :on-change #(reset! draft (.. % -target -value))
                  :on-blur #(rf/dispatch [::set-text @draft])}])))

;; fix: let the browser hold the text
(defn notes [initial-text]
  [:textarea {:default-value initial-text
              :on-blur #(rf/dispatch [::set-text (.. % -target -value)])}])
```

**Left alone:**

```clojure
;; synchronous dispatch avoids the event queue
[:input {:value text :on-change #(rf/dispatch-sync [::set-text (.. % -target -value)])}]

;; local state supplies the value even when a separate event is dispatched
(ns demo.search
  (:require [reagent.core :as r]
            [re-frame.core :as rf]))
(defn search-box []
  (let [draft (r/atom "")]
    (fn []
      [:input {:value @draft
               :on-change (fn [event]
                            (reset! draft (.. event -target -value))
                            (rf/dispatch [::search @draft]))}])))

;; with-let keeps the local atom across renders
(ns demo.filter
  (:require [reagent.core :as r]
            [re-frame.core :as rf]))
(defn filter-box []
  (r/with-let [draft (r/atom "")]
    [:input {:value @draft
             :on-change (fn [event]
                          (reset! draft (.. event -target -value))
                          (rf/dispatch [::filter @draft]))}]))

;; no text composition
[:input {:type "checkbox" :value "enabled" :on-change #(rf/dispatch [::toggle])}]

;; a component owns its input behavior
[text-field {:value text :on-change #(rf/dispatch [::set-text %])}]

;; unreadable props
[:input (input-props text)]
```

<details>
<summary>Details</summary>

Reagent 1.2.0 wraps native inputs with both `value` and `onChange`. It passes `defaultValue` to React and manages the
DOM value itself. Its change handler records the browser's value and schedules an after-render check. If the rendered
value still differs, that check writes it back to the DOM. The wrapper has cursor preservation logic, but no composition
guard.

An asynchronous re-frame `dispatch` queues the event. A render before that event runs can restore the previous text.
This is a documented dropped-character race in re-frame. React documents that change events can occur during IME
composition, when the text is still being assembled. Combining those behaviors can interrupt Chinese, Japanese or Korean
input; this rule reports that risk, rather than proving that a particular keystroke will be lost.

`dispatch-sync` processes the event immediately and avoids this queue race when the event updates the backing value
synchronously. The rule leaves it alone. A component-local `r/atom`, reset immediately to the event's text, also avoids
the queued round trip even though Reagent batches rendering. The rule exempts a `:value` written as `@draft` or
`(deref draft)` when `draft` is locally bound to a resolved `reagent.core/atom` call. It does not prove that every
handler updates that atom correctly. Committing on blur also keeps application work out of the composition session.

The rule reads native `:textarea` and `:input`, including class/id shorthand. An input needs no `:type`, or a literal
string or keyword type of `text`, `search`, `email`, `url`, `tel` or `password` (case does not matter). Other or
computed types are left alone. It requires readable props with `:value` and an `:on-change` that calls
`re-frame.core/dispatch`, resolved through requires. It follows inline `fn` and `#(...)` handlers, named handlers and
same-file function calls, with cycles stopped. Quoted calls and functions merely stored inside a handler are left alone.
Props can be literal maps, named maps, or complete `assoc`, `assoc-in` and `merge` builds read by the shared props
reader. Unreadable or partially dynamic props, uncontrolled inputs with only `:default-value`, local-only handlers,
look-alike dispatch functions and components are left alone. The rule does not trace the `:value` back through
subscriptions or analyze event registrations.

Links:

- [Reagent 1.2.0 input wrapper](https://github.com/reagent-project/reagent/blob/v1.2.0/src/reagent/impl/input.cljs)
- [Reagent 1.2.0 prop conversion](https://github.com/reagent-project/reagent/blob/v1.2.0/src/reagent/impl/template.cljs)
- [React: controlled inputs and synchronous updates](https://react.dev/reference/react-dom/components/input#my-input-caret-jumps-to-the-beginning-on-every-keystroke)
- [React: composition events](https://react.dev/reference/react-dom/components/common#compositionevent-handler)
- [React: IME composition and controlled inputs](https://github.com/react/react/issues/8683)
- [re-frame: dropped characters, dispatch-sync and local state](https://day8.github.io/re-frame/FAQs/laggy-input/)

</details>

### Effect returns undefined

`effect-returns-undefined` · default `:warning` · key `:reagent/effect-returns-undefined` · cleanup — A Reagent effect
setup can use `nil` instead of `js/undefined` in a result position.

```clojure
;; flagged
(ns demo.player (:require [reagent.hooks :as hooks]))
(hooks/use-effect
 (fn []
   (.play video)
   js/undefined)
 [source])

;; layout effect through refer
(ns demo.panel (:require [reagent.hooks :refer [use-layout-effect]]))
(use-layout-effect #(do (measure) js/undefined) [])

;; let tail
(reagent.hooks/use-effect
 (fn []
   (let [element (.-current gauge-ref)]
     (.focus element)
     js/undefined))
 [shown?])

;; if branch
(reagent.hooks/use-effect (fn [] (if ready? (start) js/undefined)) [])

;; named setup
(reagent.hooks/use-effect (fn focus-gauge [] (.focus element) js/undefined) [shown?])

;; fix
(ns demo.player (:require [reagent.hooks :as hooks]))
(hooks/use-effect
 (fn []
   (.play video)
   nil)
 [source])

;; fix nested result
(reagent.hooks/use-effect
 (fn []
   (let [element (.-current gauge-ref)]
     (.focus element)
     nil))
 [shown?])

;; fix branch
(reagent.hooks/use-effect (fn [] (if ready? (start) nil)) [])

;; fix named setup
(reagent.hooks/use-effect (fn focus-gauge [] (.focus element) nil) [shown?])

;; fix
(ns demo.panel (:require [reagent.hooks :refer [use-layout-effect]]))
(use-layout-effect #(do (measure) nil) [])
```

**Left alone:**

- React's own hooks, and a local or another namespace's hook.
- Named setup functions whose body contains a symbol or keyword token with the setup name as its name part (the text
  after the last `/`, without leading keyword colons), multi-arity functions and functions with parameters.
- Result-position calls whose head resolves outside core, including a local or another namespace's `let`, or reaches
  core through `:rename`. Only the plain core name or a qualified symbol with that name is followed.
- A hook whose whole top-level form contains any symbol or keyword token with the name part `undefined`, except the
  symbol `js/undefined`. Strings are ignored.
- A hook call containing any reader conditional or splice anywhere, including its head, setup or other arguments.
- A setup whose first body form is any map, including a namespaced map.
- A shorthand setup containing any symbol token starting with `%`.
- A hook anywhere inside `.`, `..`, `->`, `->>`, `doto`, `some->`, `some->>`, `cond->` or `cond->>`, by written name or
  resolved core head.
- A hook anywhere inside a form resolving through aliases, refers or renames to core `with-redefs`, `with-redefs-fn` or
  `binding`, whatever it rebinds. An unresolved head with one of these written names is also skipped.
- `js/undefined` outside a result position, or written inside a reader conditional or splice.
- A setup supplied as a symbol or call, whose body is not visible here.
- Quoted or discarded code and `(comment ...)` blocks.

A baseline entry covers every finding in the same hook call.

```clojure
;; left alone React interop
(ns demo.player (:require ["react" :as react]))
(react/useEffect (fn [] (.play video) js/undefined) #js [])

;; left alone method interop
(.useEffect React (fn [] js/undefined) #js [])

;; left alone local hook
(let [use-effect custom-hook]
  (use-effect (fn [] js/undefined) []))

;; left alone another namespace
(other/use-effect (fn [] js/undefined) [])

;; left alone not the last body form
(reagent.hooks/use-effect (fn [] js/undefined (start)) [])

;; left alone non-core let
(reagent.hooks/use-effect (fn [] (other/let [] js/undefined)) [])

;; left alone local let
(let [let custom-bind]
  (reagent.hooks/use-effect (fn [] (let [] js/undefined)) []))

;; left alone setup symbol
(reagent.hooks/use-effect setup [])

;; left alone name used in body
(reagent.hooks/use-effect (fn setup [] (save setup) js/undefined) [])

;; left alone namespaced map
(reagent.hooks/use-effect (fn [] #:demo{:value 1} js/undefined) [])

;; left alone shorthand argument
(reagent.hooks/use-effect #(do (save %01) js/undefined))

;; left alone enclosing thread
(-> receiver (render (reagent.hooks/use-effect (fn [] js/undefined))))

;; left alone unrelated rebinding
(binding [*print-length* 10]
  (reagent.hooks/use-effect (fn [] js/undefined)))

;; left alone computed setup
(reagent.hooks/use-effect (make-setup) [])

;; left alone helper arity
(reagent.hooks/use-effect (fn setup ([] (setup 1)) ([x] 42 js/undefined)) [])

;; left alone parameters
(reagent.hooks/use-effect (fn [x] (start x) js/undefined) [])

;; left alone condition map
(reagent.hooks/use-effect (fn [] {:post [(undefined? %)]} 42 js/undefined) [])

;; left alone replaced hook
(with-redefs [reagent.hooks/use-effect custom-hook]
  (reagent.hooks/use-effect (fn [] 42 js/undefined) []))

;; left alone quoted code
'(reagent.hooks/use-effect (fn [] js/undefined) [])

;; left alone discarded code
#_(reagent.hooks/use-effect (fn [] js/undefined) [])

;; left alone comment block
(comment (reagent.hooks/use-effect (fn [] js/undefined) []))
```

<details>
<summary>Details</summary>

**Why:** Reagent's `use-effect` and `use-layout-effect` treat any non-function return value as no cleanup. Replace
`js/undefined` with `nil`: both register no cleanup, whatever the preceding form returns. Dropping the trailing form
could expose a function returned by an earlier expression and register it as cleanup.

The rule resolves hook calls through namespace aliases and refers. It checks only a directly supplied, single-arity,
zero-argument `(fn [] ...)` or a zero-argument shorthand `#(do ...)`. A named fn is checked only when its name appears
nowhere as a symbol token in its body. It skips initial maps because postconditions can observe the return value.

From the last setup body form, it recursively follows the last body form of core `let`, `let*`, `do`, `when`,
`when-not`, `when-let` and `when-some`, and both branches of core `if`, `if-not`, `if-let` and `if-some`. An absent else
branch is `nil` and needs no change. Each branch ending in `js/undefined` gets a finding. Other calls stop the walk,
including a shadowed or non-core macro. Computed setup functions stay unchecked. Findings point at `js/undefined`;
baseline identities use the full normalized hook call so moving or reformatting it does not change them.

</details>

Set levels with [`:rules` and `:fail-level`](../severity.md#levels-and-fail-level). The current level depends on the
configuration; `--list-rules` shows it beside the default.

### `:f>` shorthand

`f-shorthand` · default `:off` · key `:reagent/f-shorthand` · cleanup — A component rendered through the `:f>`
shorthand, where `defc` defines it as a function component.

**Opt-in.** `:f>` still works and Reagent does not deprecate it, so moving to `defc` is a project's choice. Turn the
rule on with `{:rules {:reagent/f-shorthand :warning}}`. See [opt-in rules](../severity.md#opt-in-rules).

```clojure
;; config {:rules {:reagent/f-shorthand :warning}}
;; flagged
(defn- switch-inner [{:keys [label]}]
  (let [[checked set-checked] (react/useState false)]
    [:button {:on-click #(set-checked (not checked))} label]))

(defn switch [props]
  [:f> switch-inner props])

;; fix
(defc switch [{:keys [label]}]
  (let [[checked set-checked] (react/useState false)]
    [:button {:on-click #(set-checked (not checked))} label]))
```

**Left alone:**

```clojure
;; a quoted vector is data, not markup
(def example '[:f> switch-inner {}])

;; a discarded vector is not rendered
#_[:f> switch-inner {}]

;; code kept for the REPL
(comment [:f> switch-inner {}])

;; a re-frame event vector
(rf/dispatch [:f> 1])
```

<details>
<summary>Details</summary>

Why: Reagent 2.0 added `defc`, which defines a component that works with React hooks "without using them with the `:f>`
shortcut". A project that has moved to `defc` wants every component written that way. Reagent does not deprecate `:f>`,
so the rule is opt-in.

The rule reports a vector whose first item is the `:f>` keyword, once per vector, at the keyword. Left alone:

- a vector that is quoted, discarded, or sits in a style declaration, the ns form, a [data `def`](../rules.md#data-defs)
  or a `(comment …)` form
- a re-frame event or subscription vector, and a vector whose second item is a keyword, such as `[:f> :id]`
- the tested value or a test constant of a `case` or `condp`, a grouped `case` constant included
- a reader conditional branch for another platform

Identical `[:f> …]` vectors in one file share one baseline entry. Moving a component to `defc` removes all of them at
once.

</details>
