# What cljs-patrol detects

Every rule, one page per rule group. For the one-line summary of each group, see
[Rule groups](../README.md#rule-groups).

Every code block on these pages is a test. A test reads each page with regular expressions, takes out its `clojure` and
`edn` blocks, and splits them into examples. It runs each flagged, fixed and left-alone example through its rule, or on
this page through the groups that read Hiccup, and it checks each config block. So a rule change that makes an example
false fails the build. [ADR 0004](adr/0004-rule-docs-examples-are-tests.md) gives the reasons and the rules for how a
code block splits into examples.

[← back to the README](../README.md)

- **[`re-frame`](rules/re-frame.md)**
- **[`spade`](rules/spade.md)**
- **[`reagent`](rules/reagent.md)**
- **[`typography`](rules/typography.md)**
- **[`colors`](rules/colors.md)**
- **[`focus-ring`](rules/focus-ring.md)**
- **[`forbid-props`](rules/forbid-props.md)**
- **[`a11y`](rules/a11y.md)**
- **[`tests`](rules/tests.md)**
- **[`react-testing-library-cljs`](rules/react-testing-library-cljs.md)**
- **[`docstrings`](rules/docstrings.md)**
- **[`layout`](rules/layout.md)**
- **[`css-order`](rules/css-order.md)**
- **[`idioms`](rules/idioms.md)**
- **[`comments`](rules/comments.md)**

## Rule selection

`--only` and `--disable` select whole groups. Set individual rules, groups or tiers in `:rules`:

```edn
{:rules {:tier/cleanup :warning
         :idioms/* :off
         :idioms/cond-else-nil :error}
 :fail-level :error}
```

A rule key wins over a group key, then a tier key, then the rule's default. Group and tier keys cover future rules too.
`:off` omits findings from reports, counts, baseline writes and exit status. Other levels report findings; `:fail-level`
sets the lowest blocking level. See [levels and fail level](severity.md#levels-and-fail-level).

```bash
clojure -M:run --rules '{:spade/unused-styles :off}' --fail-level warning src
```

Bare keys such as `:unused-styles` work while unique. A bare and qualified key for the same rule in one map is an error.
Bare keys resolve in both maps before a flag key replaces the same config key. Specificity applies after merging, so a
flag tier key cannot override a configured group or rule key. Unknown keys and levels list valid values. A rule in an
excluded group is valid and does not enable its group. `tier` is reserved as a group id.

`--list-rules` lists each rule's bare id, qualified key, tier, platforms, default level and current level.

### Deprecated settings

`:disabled-rules` / `--disable-rules` become `:off` entries; `:fail-on` / `--fail-on` become levels and a fail level.
They print a migration warning and cannot be mixed with new settings. See [migration](severity.md#deprecated-settings).

## Data `def`s

The groups that read Hiccup, `a11y`, `forbid-props`, `reagent` and `react-testing-library-cljs`, read the value of a
data `def` as data, not as markup. Other groups, such as `layout`, read it as before.

```clojure
;; left alone: data, so the groups that read Hiccup skip it
(def avatar-schema
  [:map {:closed true}
   [:img {:optional true} [:maybe :string]]])

;; a db path
(def image-path [:img :src])

;; flagged: Hiccup, so the groups read it as before
(def logo [:img {:src "logo.png"}])

;; markup in a map
(def toast {:message "Saved" :description [:img {:src "ok.png"}]})

;; flagged: data, with markup under a cut-off, so the groups read the [:img :src] as Hiccup
(def item-schema [:vector {:render #(do [:img :src])} :int])
```

A data `def` is a `def` or `defonce` at the top level of the file, with or without metadata on its name or a docstring,
whose value is a vector that is clearly data. Its value is the last form, with `#_` forms dropped. A vector is clearly
data when one of these holds:

- It is a Malli schema all through: its head is a Malli type keyword, then an optional properties map, then children. An
  entry of a `:map`, `:multi`, `:catn`, `:altn`, `:orn` or `:andn` is `[key properties? schema]`. A child of `:enum`,
  `:=` and the other literal types is a literal value: a keyword, a symbol, a string, a number, a boolean, `nil` or a
  regular expression. Every other child is a Malli schema: a keyword, a symbol, a regular expression, a call in which
  every vector is clearly data, or a vector that is a schema all through. Every vector in a key or a value of a
  properties map, at any depth, is clearly data too.
- It has two or more elements, and each element is a keyword, such as the db path `[:settings :style]`.
- Its head is a vector, and each element is clearly data, such as a list of schemas. In such a list, and inside a call
  in a schema position, a vector of keywords whose head is an HTML tag is markup. So `[[:th :name] [:th :email]]` and
  `(def s [:vector (m/schema [:img :src])])` stay Hiccup.

The Malli type keywords that Hiccup or Garden also use, namely `:symbol`, `:>`, `:*` and `:+`, do not make a schema.
`:map` and `:set` do. An aliased `::m/schema` is not resolved, so it does not make a schema, and `:malli.core/schema`
written out does. A `#_` form is no element. Metadata on a vector is looked through, and every vector in that metadata
must be clearly data too. Any other vector is markup, as before: an element with a string, a component, a Garden rule,
or a pair such as `[:title "asc"]`. So is a value with metadata of its own, a map, a call, and a `def` inside another
form. In `.cljc` files, a top-level `def` selected by a reader conditional is a data `def` when its value meets these
rules.

The forms under a `#(…)` in the value are markup again, so the `[:img :src]` of `item-schema` keeps its findings. So are
the forms under any form that holds a symbol named `as-element` anywhere inside it, from any namespace: as a head, a
thread step such as `(-> [:img :src] r/as-element)`, an argument such as `(apply r/as-element …)`, or inside a reader
conditional or a nested call. A symbol inside a `#_` form does not count. The name is not resolved, so a wrapper from
another namespace also counts. A `fn` cannot be in a data `def`, because its parameter vector is not clearly data.

A Hiccup vector of keywords only, such as `(def greeting [:p :hello])`, is read as data, and the rules lose its
findings. An HTML image map or an SVG `<set>` that is also a Malli schema all through, such as
`[:map {:name "nav"} [:a {:href url} label]]` or `[:set {:attributeName "fill" :to "red"}]`, is data too. To keep such
markup checked, put metadata on the value, such as `(def greeting ^:hiccup [:p :hello])`, or write it in a function.

A Malli schema that one part keeps from reading as data gets a note on its findings. The note names that part and asks
to move it into its own `def` or function. Then the schema reads as data, and the findings go away:

```clojure
;; flagged: a finding on the :label entry, with a note that names (fn [_ _] "Too long")
(def title-schema
  [:map {:error/fn (fn [_ _] "Too long")}
   [:label {:title "Name"} :string]])

;; left alone: the schema reads as data
(defn too-long [_ _] "Too long")

(def title-schema
  [:map {:error/fn too-long}
   [:label {:title "Name"} :string]])
```

The note is given only when the `def` is at the top level of the file, its value is a vector with no metadata of its
own, exactly one part keeps the value from reading as data, and a symbol in place of that part makes it read as data. So
the advice works: the value must also hold no `#(…)` and no `as-element`, which end the data `def` rule, or no note is
given. That part can be a key or a value in a properties map, a form in a schema position that is not a schema, or a
form among the values of `:enum`, `:=` or another literal type that is not a literal. A part that a symbol cannot
replace, such as a whole entry with a computed key, gets no note. A finding inside that part gets no note, because the
part stays markup. The `a11y` and `forbid-props` groups add the note to their findings in the schema, and `reagent` adds
it to its fragment findings. The `react-testing-library-cljs` group adds it to a `test-id-query-on-role` finding when
the one element it counts sits in such a schema.

## Rule platforms

A group is for ClojureScript, for Clojure, or mixed. Each rule inherits its group's platforms, and only a rule of a
mixed group can narrow them to one platform. `--list-rules` shows the effective platforms of each rule. `clj` means
Clojure and `cljs` means ClojureScript.

The ten UI groups, `re-frame`, `spade`, `reagent`, `typography`, `colors`, `focus-ring`, `forbid-props`, `a11y`,
`react-testing-library-cljs` and `css-order`, apply only to ClojureScript.

The five language groups, `docstrings`, `tests`, `layout`, `idioms` and `comments`, apply to both languages, except
`js-hint-in-test`, which applies only to ClojureScript: `^js` is an externs hint that only ClojureScript reads. It keeps
its findings on `.cljs` and `.cljc`, and produces none on `.clj`. Rule ids, tiers and baseline identities are the same
on every platform.

## Reading `.cljc` files

ClojureScript groups read the `:cljs` branch of each reader conditional. If it is absent, they read `:default`. If
neither branch exists, they skip the conditional. Splicing conditionals insert the selected forms into their parent.
Nested conditionals follow the same rules.

The language groups, `docstrings`, `tests`, `layout`, `idioms`, and `comments`, read the written source once. They keep
reading all branches. A rule keeps a finding in a `.cljc` file when it supports either platform. This behavior does not
depend on `--experimental-clj`.

Namespace imports are read separately for Clojure and ClojureScript. A call inside a reader branch uses that platform's
aliases and refers. A platform without an ns form keeps an unknown context. A shared head resolves only when its active
platforms agree, so a rewrite does not change a different var on the other platform. Agreement compares the resolved
target: different platform namespace names do not hide a shared core call. Imports behind `#?` and `#?@`, including
nested conditionals, keep their libspec options together. Core shadowing uses the same branch contexts: a definition
confined to `:clj` does not shadow core in `:cljs`. ClojureScript groups use only the projected ClojureScript imports.

A written branch that neither tracked platform selects, such as `:bb`, `:node`, `:default-only` or a custom feature,
uses both tracked namespace contexts. Language checks still read its source. An imported head resolves only when those
contexts agree; conflicting imports prevent a rewrite. A `:default` branch selected by a tracked platform uses that
platform's imports as usual. In the fallback, core names remain uncertain when the written source excludes or defines
them, or changes the namespace inside any branch.

Malformed namespace forms or import options fall back to unknown namespace information with every core name treated as
potentially shadowed. Analysis continues for the rest of the file. Namespace-changing calls, including `require`, `use`,
`refer` and `import` inside conditional bodies, also make core names uncertain.

The shared reader reads `:require`, `:require-macros`, `:use` and `:use-macros`, including prefix lists. It reads
options in pairs and ignores trailing flags such as `:reload`. It keeps `:as` and `:as-alias`, selected imports
(`:refer`, `:only` and `:refer-macros`), exclusions and renames. A renamed import resolves to the original var; its old
name is no longer imported. Wildcard imports (`:refer :all` and `:use` without `:only`) keep their namespace and
exclusions. Rules can match them against the library vars they check, without loading the library or evaluating its
code.

Regular and macro imports stay separate. Head lookup checks regular imports before macro imports. The tests group also
reads macro aliases when assigning test roles. Auto-resolved keywords use the regular alias. Definitions inside
discarded forms, quotes and `comment` forms still count as shadowing core names. Imported names retain their usual
lookup precedence. The tests group still checks unknown test-like heads as described in [Tests](rules/tests.md).

## Experimental: reading `.clj` files

The tool reads `.cljs` and `.cljc`. Five of its groups are not about ClojureScript at all: `docstrings` enforces the
bbatsov style guide, `tests` enforces conventions on `clojure.test` code, `layout` reports what cljfmt's keypair split
leaves behind, `idioms` reports code a core idiom says more plainly, and `comments` reports code left in comments. Their
rules hold on `.clj` too, except the ClojureScript-only test rule listed above. `--experimental-clj` lets these groups
read `.clj` files:

```bash
clojure -M:run --experimental-clj --only docstrings,tests,layout,idioms,comments src test
```

Or in `.cljs-patrol/config.edn`:

```clojure
{:experimental-clj true}
```

The flag widens discovery and nothing else. Every group that reads Hiccup, re-frame or Spade keeps to `.cljs`/`.cljc`,
so a `.clj` file in the tree is read by `docstrings`, `tests`, `layout`, `idioms` and `comments` and skipped by the rest
even with all groups enabled.

The mode remains experimental while its JVM coverage is checked on more codebases. Narrow a run with `--only` or
snapshot existing findings with [`--baseline`](baseline.md).
