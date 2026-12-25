# Tests rules

The rules of the `tests` group: what each one flags and what it deliberately leaves alone. Each rule carries the key
that the baseline uses, and its [tier](../severity.md#tiers).

[← all rule groups](../rules.md) · [← back to the README](../../README.md)

Run this group alone with `--only tests`. Its settings live under `:tests` in `.cljs-patrol/config.edn`; see
[Test paths](#test-paths).

Rules apply to Clojure and ClojureScript, except for the **ClojureScript-only** rules `js-hint-in-test` and
`computed-color-literal`. Reading `.clj` requires [`--experimental-clj`](../rules.md#experimental-reading-clj-files).

## Rules

### `deftest` leading article

`deftest-leading-article` · default `:warning` · key `:tests/deftest-leading-article` · cleanup · config
[`:paths`](#test-paths) — A test name opening with `a-`, `an-` or `the-`.

```clojure
;; flagged
(deftest the-panel-opens
  (is (open? (panel))))

;; fix
(deftest panel-opens
  (is (open? (panel))))
```

**Left alone:**

```clojure
;; an article inside the name is fine
(deftest escape-closes-the-modal
  (is (closed? (modal))))

;; a project's wrapper is not clojure.test or cljs.test
(my.test/deftest the-panel-opens)
```

<details>
<summary>Details</summary>

The three rules `deftest-leading-article`, `assertion-message-inline` and `conditional-assertion` check `deftest`
(including `deftest-`), `is` and `testing` forms. A bare name is left alone only when the file defines it at the top
level with a `def` form or `declare`. A definition inside a discarded or quoted form or a `comment` block does not hide
a test head. Local bindings and refers do not hide bare test heads. A mapped wrapper is checked as its `:lint-as`
target.

Qualified heads are checked when their alias or macro alias names `clojure.test` or `cljs.test`, or when the alias is
unknown. A known alias from another namespace is left alone unless `:lint-as` maps it to a test var. A dotted prefix
with no matching alias is treated as a full namespace; fully qualified heads from other namespaces also need a mapping.

A test var whose name opens with `a-`, `an-` or `the-`. A test named after the claim it makes is a sentence, and the
article at the front of one carries nothing an identifier needs: the reader is scanning for the subject, and the first
word is not it. `the-status-label-is-rendered` becomes `status-label-is-rendered`. Only the front is flagged — an
article inside the name is grammar, so `escape-closes-the-modal` and `without-on-select-the-row-is-not-a-button` are
left alone, and a word that merely opens with those letters (`another-claim-holds`, `theme-switches-to-dark`) is not an
article: the hyphen is what tells them apart. The name is read through metadata on the var, so
`(deftest ^:async the-panel-loads-lazily …)` counts. Point the tool at the test directory to use this group. On a
codebase that predates the convention, `--baseline-write` snapshots what is there so only new names are reported.

```clojure clj
;; flagged
(deftest the-file-name-is-preserved
  (is (= "notes.txt" (.getName (clojure.java.io/file "notes.txt")))))

;; fix
(deftest file-name-is-preserved
  (is (= "notes.txt" (.getName (clojure.java.io/file "notes.txt")))))
```

</details>

### Assertion message inline

`assertion-message-inline` · default `:warning` · key `:tests/assertion-message-inline` · cleanup · config
[`:paths`](#test-paths) — An assertion message on the same line as what it checks.

```clojure
;; flagged
(deftest totals
  (is (= 4 (total [2 2])) "two items add up"))

;; fix
(deftest totals
  (is (= 4 (total [2 2]))
      "two items add up"))
```

**Left alone:**

```clojure
;; a file-defined validation helper is not a test assertion
(defn is [value message]
  (when-not value
    (throw (ex-info message {}))))

(is (pos? n) "n must be positive")
```

<details>
<summary>Details</summary>

An `is` form is checked unless the file defines the bare name or a qualified head names another namespace, as described
under [`deftest` leading article](#deftest-leading-article). Assertions in helpers and fixtures count too; an enclosing
`deftest` is not required. A wrapper is checked when `:lint-as` maps it to a test assertion.

An `(is …)` whose message shares a line with the expression it describes. The two say different things — one is what
ran, the other why the answer matters — and a reader scanning a test body for either has to read past the other to find
it. Put the message on its own line under the expression, which is how the style guide's own examples are written. The
closing line of a multi-line expression counts as sharing, so `(is (= 4\n (+ 2 2)) "…")` is flagged while the same
message on the next line is not. Only a string written out is flagged; a message named by a symbol is not the shape the
convention is about, and an assertion with no message says nothing either way.

</details>

```clojure clj
;; flagged: assertion messages need their own line in JVM tests too
(deftest empty-cart
  (is (zero? (count [])) "cart starts empty"))

;; fix
(deftest empty-cart
  (is (zero? (count []))
      "cart starts empty"))
```

### Conditional assertion

`conditional-assertion` · default `:warning` · key `:tests/conditional-assertion` · cleanup · config
[`:paths`](#test-paths) — A test that works out what to expect while it runs.

```clojure
;; flagged
(deftest owner-label
  (doseq [owner? [true false]]
    (is (= (if owner? "You" "Them") (label owner?)))))

;; fix
(deftest owner-label
  (doseq [[owner? expected] [[true "You"] [false "Them"]]]
    (is (= expected (label owner?)))))
```

**Left alone:**

```clojure
;; a project's assertion wrapper is not clojure.test or cljs.test
(when ready
  (my.test/is (= expected actual)))

;; the literal states the expectation; the guard only keeps the actual value safe
(is (= :order/empty
       (when (map? result)
         (:code result))))

;; the assertion just before the guard fails when the guard does not hold
(deftest order-response
  (is (= 200 status))
  (when (= 200 status)
    (is (= :order/empty (:code body)))))

;; the body of thrown? and thrown-with-msg? is the code under test
(is (thrown-with-msg? ExceptionInfo #"cancelled"
                      (if children?
                        (run-in-children tasks)
                        (run tasks))))

;; the local states the expectation; the conditional only picks which call runs
(doseq [[children? expected-exit] [[true 2] [false 3]]]
  (is (= expected-exit
         (if children?
           (run-in-children tasks)
           (run tasks)))))
```

<details>
<summary>Details</summary>

An `is` form is checked unless the file clearly gives the name another meaning, as described under
[`deftest` leading article](#deftest-leading-article), including in helpers and fixtures. A wrapper is checked when
`:lint-as` maps it to a test assertion.

A test that decides what to assert while it runs. Three shapes, one defect: the test does not state what it expects, it
works it out.

- **The expected value is computed** — `(is (= actual (if owner? false true)))` re-derives the answer, so a mistake
  shared with the code under test passes unnoticed, and a reader cannot see the expectation without simulating it
- **A conditional picks between assertions** — `(if owner? (is …) (is …))`, the same thing spread over two branches
- **A guard can skip the assertion** — `(when title-link (is …))`. When it does not hold the test runs no assertion at
  all and reports success having checked nothing. A `when` or `when-not` is left alone when an `is` directly before it,
  or before other `is` forms directly before it, asserts the same condition: the test then fails instead. The two
  conditions must be written the same way, and `(is (not x))` goes with `(when-not x …)`. A guard on an assertion,
  `(when (is x) …)`, is left alone too

Write a table instead: pair each input with the value it should produce and walk it with `doseq`, so every case states
its own expectation. A conditional inside a function literal is left alone — `#(when (= 1 (:id %)) %)` handed to `some`
branches per element of a collection, not per assertion. In a resolved core comparison (`=`, `not=`, `==`) whose other
argument is a literal (a string, number, keyword, boolean, nil, quoted form, or a collection of those), a conditional on
the actual side is left alone: the literal states the expectation, and when the guard does not hold the comparison fails
rather than being skipped. A local binding named `=`, `not=` or `==` does not receive this exemption, even with an
explicit core refer. In a resolved core comparison of exactly two arguments, an `if` or `if-not` whose two branches are
both calls is left alone too when the other argument is a name without a namespace: the name states the expectation, and
the conditional only picks which code runs. A branch that works out a value in place is still reported: a literal, a
quoted form, another conditional, or `let`, `letfn`, `do`, `fn`, `loop`, `for`, `or`, `and`, `cond->` or `cond->>`,
written bare or from `clojure.core` or `cljs.core`, including the `*` forms such as `let*`. These are missed: a pair of
calls that work out the expected value, such as `(if owner? (label :you) (label :them))`; a branch built with `->`,
`->>`, `some->`, `some->>`, `as->`, `binding` or `doto`, since these usually wrap the call under test; and a conditional
in the test or in the call arguments of such an `if`. A conditional in the body of a bare `thrown?` (after the class) or
`thrown-with-msg?` (after the class and the pattern) is left alone: the class and the pattern state the expectation.
Reported rather than blocking, because the guard shape has defensible uses: a `when` narrowing a `doseq` to the
combination under test reads as deliberate. Set `:tests/conditional-assertion :error` in `:rules` to enforce it.

```clojure clj
;; flagged
(deftest parses-boolean
  (doseq [text ["true" "false"]]
    (is (= (if (= text "true") true false) (Boolean/parseBoolean text)))))

;; fix
(deftest parses-boolean
  (doseq [[text expected] [["true" true] ["false" false]]]
    (is (= expected (Boolean/parseBoolean text)))))
```

</details>

### Var deref in test

`var-deref-in-test` · default `:warning` · key `:tests/var-deref-in-test` · cleanup · config [`:paths`](#test-paths) — A
test reaching a var through its var quote.

```clojure
;; flagged
(deftest parses
  (is (= 1 (@#'app.core/parse-count "1"))))

;; fix
;; the public fn that calls parse-count
(deftest parses
  (is (= 1 (app.core/read-count "1"))))
```

The same holds in a Clojure test:

```clojure clj
;; flagged
(deftest parses-size
  (is (= 2 (@#'app.core/parse-size "2"))))

;; fix
;; the public fn that calls parse-size
(deftest parses-size
  (is (= 2 (app.core/read-size "2"))))
```

<details>
<summary>Details</summary>

A test reading a var through its var quote: `@#'ns/x`, `(deref #'ns/x)`, `@(var ns/x)` or `(deref (var ns/x))`, with
metadata on either part read through. Reaching for the var object rather than calling the thing couples the test to how
the namespace is put together, and a var that is `^:private` is reached this way precisely because it was not meant to
be. Call it through the public entry point that uses it, or move it somewhere it can be public.

Only in a namespace whose name ends in `-test`. Every other rule in this group is anchored to a test construct by its
shape; a var deref is legal anywhere, so without an anchor the rule reports production code — and the group runs by
default. The anchor is the namespace rather than an enclosing `deftest`, because the reads that matter sit in a fixture
or a helper beside the tests as often as inside one. Left alone: a var quote that is **not** dereferenced, which is how
`with-redefs-fn` and `use-fixtures` take one; a deref of anything that is not a var quote; a call to another function
whose name merely ends in `deref`, since the head is compared in full; and anything inside a quoted or discarded form,
written out or in reader syntax.

Privacy itself is not checked — nothing here resolves a var across namespaces — so a public var read this way is
reported too. That is deliberate: it is a var deref whichever it is, and the fix is the same.

</details>

### `^js` hint in test

`js-hint-in-test` · default `:warning` · key `:tests/js-hint-in-test` · cleanup · ClojureScript-only · config
[`:paths`](#test-paths) — A `^js` hint in test code on a value that no interop call reads.

```clojure
;; flagged
(deftest chart-renders
  (let [^js el (render-chart)]
    (is (some? el))))

;; fix
(deftest chart-renders
  (let [el (render-chart)]
    (is (some? el))))
```

**Left alone:**

```clojure
;; left alone: .getObjects reads canvas, so the hint stops an :infer-warning
(deftest objects
  (let [^js canvas (load-canvas)]
    (is (= 4 (count (.getObjects canvas))))))

;; left alone: inline on the target of the interop call
(deftest first-object
  (is (some? (first (.getObjects ^js (load-canvas))))))

;; left alone: threaded into a property read
(deftest pending-op
  (let [^js el (render-chart)]
    (is (= "2" (-> el .-dataset .-pendingOp)))))

;; left alone: a hint on what a helper returns, which its callers read
(defn- ^js load-canvas [] (render-chart))
```

<details>
<summary>Details</summary>

A `^js` type hint tells shadow-cljs that a value is a JS object. shadow-cljs reads the hint in every build, not only
under `:advanced`: when an interop call reads a value it cannot type, it prints an `:infer-warning` ("Cannot infer
target type"), in a test build too. The value can reach that call in many ways: as the target itself, through a name it
is bound to, a thread, a branch, a return, or a macro. So the rule flags a hint only when it can see that the value
reaches none of them, and leaves every other hint alone. A wrong flag would send someone to remove a hint the build
needs.

The rule flags:

- A hint on a name that a known form binds — a `let`-like form, `doseq` or `for` bindings, a parameter of `fn`, `defn`,
  `reify` or `deftype`, a `deftype` field, destructuring, or the name of `this-as` or `catch` — when every use of that
  name in compiled code is harmless.
- A hint on a value in a harmless place.

A use is harmless when it is an argument of a plain function call other than the target of an interop call, such as
`(fake-event el)`, `(js/getComputedStyle el)` or `(.valid GapCursor el)`; an element of a literal collection in such a
place, or of a `#js` literal; or a use that carries a tag of its own, such as `(.-p ^js el)`. Code that shadow-cljs
never compiles does not count, and a hint there is not checked: `#_`, a quoted form, a syntax-quoted form outside `~`,
`(comment …)`, and a reader conditional branch for another platform, such as `:clj`, `:cljr` or `:bb`. A `:default` or a
custom feature branch counts as compiled, since the reader may take it. A use inside a `:cljs` branch stands where the
conditional stands. Names compare as written, so `other/el` is not the local `el`.

The rule leaves a hint alone wherever the value can be handed on: as an argument of a core macro or special form, such
as `if`, `let`, `do`, a thread, `binding`, `as->`, `with-redefs` or `time`; of `are`, `async`, `testing` or `this-as`;
of any head named `def…` or `with-…`, or named like a core macro, qualified or not, or that the ns form names as a macro
through `:refer-macros` or `:require-macros`, such as `s/defn` or `m/doto`; as the last form of a body or an arity, also
in `letfn`; as a `def` value; or in a collection right after a head it does not know, which could be the bindings of a
macro such as `p/let`. A plain call is any other head: a project or library function, a `js/` global, a constructor, or
a core function. A bare core name the resolver cannot place, for example under `:refer :all`, is read as core's. So the
rule also leaves some hints that nothing reads, such as a `defmethod` arglist or a hint on a `binding` value.

The rule cannot tell when shadow-cljs would print no warning anyway. It skips the warning for property names it knows
from its externs, such as the DOM's `width`, `textContent`, `value` or `focus`, and for a value it already types as JS,
such as `js/document`. The rule reads no externs and does not type values, so it leaves such hints too.

Both spellings count — `^js` and `^{:tag js}`. Left alone: `^js/Foo`, which names a type rather than asking for
inference, and `^clj`, `^boolean`, `^:private` and every other tag; the symbol `js` anywhere but the tag slot, so
`^:private js` and `^{:doc js}` are not hints. Only test code is read: in source, the rule leaves every hint alone.

</details>

### Literal constant assertion

`literal-constant-assertion` · default `:warning` · key `:tests/literal-constant-assertion` · cleanup — An assertion
comparing a string literal with the constant defined as that same string.

```clojure
;; flagged
(def file-failed-message "We couldn't read this file")

(deftest file-failed-copy
  (is (= "We couldn't read this file" file-failed-message)))

;; fix
(def file-failed-message "We couldn't read this file")

(defn toast-for [{:keys [files]}] {:message (when (seq files) file-failed-message)})

(deftest upload-failure-fires-file-reading-toast
  (is (= file-failed-message (:message (toast-for {:files [:report]})))
      "file-reading heading when submit had files"))
```

**Left alone:**

```clojure
;; a fn's output
(defn describe [title] (str "Search case " (or title "Untitled")))

(deftest describe-falls-back-to-untitled
  (is (= "Search case Untitled" (describe nil))))

;; a computed constant
(def completed-message (str "Smart Search " "completed"))

(deftest completed-copy
  (is (= "Smart Search completed" completed-message)))

;; a local may shadow the constant
(def label "View Results")

(deftest label-copy
  (let [label "View Results"]
    (is (= "View Results" label))))
```

<details>
<summary>Details</summary>

An `(is (= "…" constant))` in test code, in either order and with or without a message, where the constant is a
top-level `(def name "…")` of that same string anywhere in the run, source or test directory. It fails on every edit to
the copy and on nothing else, and the fix is always to update both files, so it records the definition rather than
testing anything. Compare against the constant where the test is about which message the code picks, and assert the
literal where it is about what the user reads, such as `(s/get-by-text "Save")` in a render test. A message does not
exempt the assertion: a deliberate pin on a storage key or an event name repeats its definition all the same, and the
place to record the agreed value is the review that changes it.

A qualified symbol is read through the namespace's aliases, or as a namespace name when no alias matches; an unqualified
one through `:refer`, or as the file's own namespace. The symbol counts only when its name appears nowhere else in its
top-level form, as a symbol or a keyword, qualified or not, since a binding, a `with-redefs` or a `binding` that could
change its value writes the name a second time.

Left alone:

- a constant built by an expression, or a `goog-define` (a build can override its value)
- a `def` behind a reader conditional, a var defined as two different strings, and files without an `ns` form
- a comparison of more than two values, and an `=` not directly inside `is`
- anything in a `comment` block or a quoted or discarded form, and assertions outside [test code](#test-paths)

</details>

### Computed color literal

`computed-color-literal` · default `:off` · key `:tests/computed-color-literal` · cleanup · ClojureScript-only — An
assertion compares a computed style's color with a literal.

**Opt-in.** A test may assert a literal on purpose, such as a color the component sets directly. The rule cannot tell
that case from a pinned token value. Turn it on with `{:rules {:tests/computed-color-literal :warning}}`.

```clojure
;; config {:rules {:tests/computed-color-literal :warning}}
;; flagged
(deftest banner-uses-notice-edge
  (render! [banner {:kind :notice}])
  (let [style (js/getComputedStyle (s/get-by-role "status"))]
    (is (= "rgb(245, 166, 35)" (.-borderTopColor style)))))

;; fix
(deftest banner-uses-notice-edge
  (render! [banner {:kind :notice}])
  (let [style (js/getComputedStyle (s/get-by-role "status"))]
    (is (= (test-utils/token-color tokens/notice-edge) (.-borderTopColor style)))))
```

**Left alone:**

```clojure
;; config {:rules {:tests/computed-color-literal :warning}}
;; transparent background
(is (= "rgba(0, 0, 0, 0)" (.-backgroundColor (js/getComputedStyle banner))))

;; explicit white foreground
(is (= "rgb(255, 255, 255)" (.getPropertyValue (js/getComputedStyle banner) "color")))

;; a value from the theme map
(is (= "#ff0000" (:color theme)))

;; the test sets a style
(deftest card-title-uses-accent
  (.setProperty (.-style card) "--card-accent" "rgb(0, 38, 255)")
  (is (= "rgb(0, 38, 255)" (.-color (js/getComputedStyle title)))))

;; a custom property, the token's own definition
(is (= "#1a73e8" (.getPropertyValue (js/getComputedStyle root) "--brand-color")))
```

<details>
<summary>Details</summary>

A palette change can break this assertion even when the component still uses the intended token. The example helper
paints a hidden element with the token's CSS variable and reads its computed color in the same browser.

Either side of a two-argument `=` can hold the literal. The rule recognizes whole hex strings with 3, 4, 6 or 8 digits
and the functions `rgb`, `rgba`, `hsl` and `hsla`, ignoring case. It skips black and white, whatever their alpha, in
their hex and integer `rgb` forms.

It also skips every assertion in a test that sets a style or writes a color anywhere else, since the asserted color may
then be the test's own input. The test counts with the file's `use-fixtures` forms, every same-file definition they
name, such as a render helper or a fixture function, and the definitions those name in turn. A test sets a style through
a `:style` key, a `"style"` string, `.setProperty`, `setStyle`, or an element's `.-style` or `.-cssText`. A color is a
hex or color function, or a CSS `color:` declaration, anywhere in a string, such as `"1px solid #0026ff"`, including the
colors of the test's other assertions. A test that asserts two colors, or that renders under a styled wrapper, is
therefore missed. Some ways to set a color are not seen, so their assertions are still reported: a named color outside a
`color:` declaration, such as `background: blue`, a `"style.color"` path for `oset!`, a dotted `.-style.color` field, a
named color passed as a prop, such as `{:color "blue"}`, and a helper defined by a macro other than `def`, `defn`,
`defn-` or `defonce`.

The other side must read `.-color` or a field ending in `Color`, or call `.getPropertyValue` with `"color"` or a
property name ending in `-color`, other than a custom property such as `--brand-color`. The receiver can be a direct
`(js/getComputedStyle …)` or `(.getComputedStyle js/window …)` call, or a name bound directly to one by `let`,
`when-let` or `if-let`. Helpers and threading macros are outside its scope. See [test paths](#test-paths) and
[wrapper macros](#wrapper-macros-lint-as).

</details>

## Test paths

`var-deref-in-test`, `js-hint-in-test`, `literal-constant-assertion` and `computed-color-literal` need to identify test
code. Out of the box, a namespace whose name ends in `-test` is taken as test code. Where that convention does not hold,
name the directories instead, in `.cljs-patrol/config.edn`:

```clojure
{:tests {:paths ["test" "spec"]}}
```

A file under any of them is test code whatever its namespace is called, and a configured path replaces the naming
convention rather than adding to it. Paths match a whole segment at a time, so `test` does not match `src/latest/`, and
a path written as several segments (`src/spec`) matches that run wherever it appears. One path may be written on its own
rather than in a vector.

### Wrapper macros (`:lint-as`)

Map project wrappers to test vars to apply `deftest-leading-article`, `assertion-message-inline`,
`conditional-assertion` and `computed-color-literal` to them:

```clojure
{:tests {:lint-as {my.test/deftest clojure.test/deftest
                   my.test/is      clojure.test/is
                   my.test/testing clojure.test/testing}}}
```

Like clj-kondo's `:lint-as`, the target determines how the wrapper is checked. Keys must be qualified symbols. Values
must be `clojure.test` or `cljs.test` vars named `deftest`, `deftest-`, `is` or `testing`. A non-map or an invalid entry
stops the run with a config error.

Aliases, explicit refers and macro imports identify mapped wrappers. Top-level definitions shadow unqualified wrapper
heads. Fully qualified wrappers and known aliases from other namespaces are left alone without a mapping. Bare test
heads are checked even when referred from another namespace. Imports the namespace reader cannot identify use the same
unknown-name fallback as test heads; they do not resolve differently named wrappers to their targets.

Set levels with [`:rules` and `:fail-level`](../severity.md#levels-and-fail-level). The current level depends on the
configuration; `--list-rules` shows it beside the default.
