# Idioms rules

The rules of the `idioms` group: what each one flags and what it deliberately leaves alone. Each rule carries the key
that the baseline uses, and its [tier](../severity.md#tiers).

[← all rule groups](../rules.md) · [← back to the README](../../README.md)

Run this group alone with `--only idioms`. Its settings live under `:idioms` in `.cljs-patrol/config.edn`; see
[Idioms options](#idioms-options).

Rules apply to Clojure and ClojureScript. Reading `.clj` requires
[`--experimental-clj`](../rules.md#experimental-reading-clj-files).

## Rules

### Nested call chain

`nested-call-chain` · default `:warning` · key `:idioms/nested-call-chain` · cleanup · config
[`:min-calls`, `:higher-order-weight`](#idioms-options) — Nested calls a thread would read top to bottom.

```clojure
;; flagged
(defn active-users [rows]
  (set (filter active? (map :user rows))))

;; a thread-first chain
(defn top-result [response]
  (select-keys (first (get-in response [:body :results])) [:id :title]))

;; fix
(defn active-users [rows]
  (->> rows (map :user) (filter active?) set))

;; a thread-first chain
(defn top-result [response]
  (-> response (get-in [:body :results]) first (select-keys [:id :title])))
```

**Left alone:**

```clojure
;; only two calls
(defn sorted-ids [xs] (vec (sort xs)))

;; a predicate on top reads worse threaded
(defn member? [items id] (contains? (set (map :id items)) id))

;; the nested call is the path, not the data
(defn draft [db] (get-in db (editor-path :draft)))

;; vec-of-map-filter asks for (mapv :id (:items order)), two calls
(defn item-ids [order] (vec (map :id (:items order))))
```

<details>
<summary>Details</summary>

Three or more calls nested one inside another, each passing the one below it where a thread would:
`(set (filter f (map g xs)))` threads to `(->> xs (map g) (filter f) set)`, and
`(select-keys (first (get-in m [:a])) [:b])` to `(-> m (get-in [:a]) first (select-keys [:b]))`. The reader starts at
the innermost form and works outwards; a thread reads top to bottom in the order the calls run. The finding spells out
the rewrite, with every part exactly as written, and is keyed by the operator it suggests, `->` or `->>`. A `#(…)` is
read the same way and threads to `#(-> % distinct sort vec)`.

It reports only what it can rewrite without a judgement call:

- **Every step passes the call below it in the slot a thread fills,** the first argument for `->` or the last for `->>`,
  so the rewrite expands back to exactly the code that was written. A one-argument call fits either. A call of more
  arguments counts only where the nested call is the function's data: the last argument of `map`, `filter`, `remove`,
  `keep`, `mapcat`, `sort-by`, `group-by`, `take`, `drop`, `partition`, `reduce`, `into`, `cons`, `str/join` and the
  like, or the first of `get`, `get-in`, `assoc`, `update`, `dissoc`, `select-keys`, `merge`, `conj`, `str/split`,
  `str/replace` and the like, and of a `.method` call — each at the argument counts that take data, so the transducer
  `(map f)` and the two-collection `(map f xs ys)` end the chain. `(get-in db (path))` nests a call too, but the call is
  the path, and threading it reads backwards. A name an enclosing form binds — a `let`, a `for` or `doseq` binding, a fn
  parameter of any `def`-headed form or a named fn's own name, a `:keys` entry, a `letfn`, a record field, a method
  parameter, an `amap` or `areduce` binding — is a local, and gets no data slot whatever core function it shares a name
  with. A call holding a comment or a `#_` form ends the chain, and so does a step of `->`, `->>`, `some->`, `some->>`,
  `doto` or `..`, and the step of a `cond->` / `cond->>` pair, which all take an argument they do not write out, also
  under metadata, a reader conditional or a `#?@` splice, and inside a thread that is itself a step of `->`; an `as->`
  step and a `cond->` test do write theirs, and count
- **Every head is known to be a function** — a keyword, interop (`.method`, `.-field`, `Ctor.`, `js/f`, `Class/static`),
  a `clojure.core` / `cljs.core` or `clojure.string` function written plain, through an alias or through `:refer`, or a
  var the project defines with `defn`, `defn-` or `defmulti`. A project var counts only with one argument, since its
  data slot is not known, and only when it is defined under the same source directory the run reads, since each
  directory passed on the command line is analyzed on its own. Threading cannot change what a macro does, but it changes
  how it reads: `(-> xs sort vec delay)` looks like four steps run in order while the `delay` defers the other three. So
  a local, a library var the scan cannot read and a name the namespace defines any other way all end the chain
- **A chain is reported once.** A chain that switches between `->` and `->>` splits into parts. A one-argument step at
  the switch, such as `count` or `sort`, goes with the `->>` part, whether that part is inside or outside:
  `(get (first (sort (map f (filter g xs)))) :k)` is reported as `(->> xs (filter g) (map f) sort first)`, and
  `(mapv f (range (count (get-in db path))))` as `(->> (get-in db path) count range (mapv f))`. It goes with the `->`
  part only when no part is long enough otherwise. Only the longest part is reported, the innermost on a tie, so one
  form never gets two threads
- **A `vec` that [`vec-of-map-filter`](#vec-of-map-filter) flags is not a step.** The chain is measured below it and
  above it, never through it, so the thread never ends in a `vec` that rule would flag again:
  `(vec (filter f (map g (h xs))))` is reported as `(->> xs h (map g) (filter f))` in place of the `filter` call. Either
  finding can be fixed first, and both lead to `(->> xs h (map g) (filterv f))`: the `vec` around the thread is flagged
  in turn and asks for `filterv` as its last step, and `vec-of-map-filter` asks for `(filterv f (map g (h xs)))`, which
  this rule threads

Left alone as well: a predicate — a name ending in `?`, such as `contains?`, `every?`, `str/includes?` or `nil?` — or a
`not`, `boolean`, `seq`, `not-empty` or `some` at the top of what would be threaded, which is not counted, since a test
reads worse at the end of a thread, so `(is (nil? (:id (first xs))))` and `(contains? (set ids) id)` are not reported; a
call on a literal, which stays the thread's starting value, so `(:question (:params (request-to "/qa")))` is two steps
above `(request-to "/qa")` rather than three, unless it is the collection of a `->>` step,
`(->> [3 1 2] (map inc) sort vec)`; the list a reader conditional holds; and anything quoted, discarded or inside
`(comment …)`.

```clojure clj
;; flagged
(defn normalized-name [^String name]
  (.toLowerCase (.trim (.substring name 1)) java.util.Locale/ROOT))

;; fix
(defn normalized-name [^String name]
  (-> name (.substring 1) .trim (.toLowerCase java.util.Locale/ROOT)))
```

</details>

### Short thread

`short-thread` · default `:warning` · key `:idioms/short-thread` · cleanup · config
[`:min-calls`, `:higher-order-weight`](#idioms-options) — A thread below the nested-call threshold.

```clojure
;; flagged
(-> rows count inc)

;; keyword step
(-> user :name)

;; thread-last step
(->> xs (map :id))

;; fix
(inc (count rows))

;; keyword step
(:name user)

;; thread-last step
(map :id xs)

```

**Left alone:**

```clojure
;; enough calls, including initial value
(-> (distinct rows) count inc)

;; no steps
(-> rows)

;; empty list initial value
(-> () count)

;; conditional thread
(some-> user :name)

;; macro step
(-> rows (when ready))

;; interop step
(-> text .trim)

;; comment carries context
(-> rows
    ;; count includes pending entries
    count)
```

<details>
<summary>Details</summary>

The hint shows the complete nested form. Its calls use the same counting as [`nested-call-chain`](#nested-call-chain),
including initial calls, wrappers, literal starting values and the higher-order weight. A reported thread's nested
rewrite stays below that rule's threshold. A reported nested chain's thread rewrite is left alone by this rule. Both use
form-keyed baseline identities.

Only literal `->` and `->>` heads, unqualified or qualified with `clojure.core` or `cljs.core`, qualify. Each step must
be a known function and fill the data slot followed by `nested-call-chain`. At least one step is required. The count
includes enclosing calls that would receive the nested rewrite, so `(inc (-> rows count inc))` stays written.

Certainty comes from tokens, without trying to recognize every binding form. If an arrow symbol appears outside a list
head anywhere in the file, including qualified destructuring entries, parameters, imports and quoted data, short threads
stay written and higher-order bonuses are off. Multiple `ns` forms or any `in-ns` have the same effect. Excluded or
renamed arrows and call names also stay written. A bare function step may name core only when no other token use or
local binding makes that name uncertain. Scope checks also protect list-head bindings such as `letfn` names and the
output arrow of a weighted hint. This gives up findings when the file cannot establish a safe rewrite.

Every ancestor must establish an evaluated position. Core function calls qualify. These core forms qualify where they
normally evaluate their arguments or bodies: `let`, `letfn`, `loop`, `if`, `if-not`, `when`, `when-not`, `when-let`,
`if-let`, `when-some`, `if-some`, `do`, `cond`, `and`, `or`, `fn`, `defn`, `defn-`, `def`, `defonce`, result branches of
`case`, bodies of `doseq` and `for`, and bodies of `try`, `catch` and `finally`. `clojure.test/testing` also qualifies.
Vectors and map values inherit their ancestors' context. Set elements, map keys and operands of `clojure.test/is` stay
written to preserve readable literals and assertion dispatch. Core ancestors require no project definition of that name
in the file's namespace. Project calls, unknown heads and all other macros stay written: a macro may treat an argument
as data. Threads and other threading macros also stay written because they insert arguments.

Reader conditionals and splices, metadata, namespaced maps, quoting, discards and comments in the thread or an enclosing
form prevent a rewrite. Interop steps, macro steps, unknown initial calls, empty-list initial values and unsupported
argument counts also stay written. Any bare step named by the higher-order function list stays written at every weight,
because moving that name into a call head can change the other rule's count.

```clojure
;; flagged: binding initializer evaluates normally
(let [size (-> rows count)] size)

;; fix
(let [size (count rows)] size)

;; left alone: unknown call may interpret nested vectors as data
(build-layout [(-> rows count)])

;; left alone: enclosing call would reach the nested threshold
(inc (-> rows count inc))

;; left alone: matching direction has unsupported map arity
(->> ys (map + xs))

;; left alone: arrow token outside list head disables short threads throughout file
(let [{:keys [lib/->]} row] nil)
(-> rows count)
```

```clojure
;; config {:idioms {:higher-order-weight 2}}
;; flagged: map counts as two, below three
(->> xs (map :id))

;; fix
(map :id xs)

;; left alone: map plus distinct reaches three
(->> xs (map :a) distinct)
```

</details>

### Cond else nil

`cond-else-nil` · default `:warning` · key `:idioms/cond-else-nil` · cleanup — A `cond` closing on an `:else nil` it
returns anyway.

```clojure
;; flagged
(defn badge [status]
  (cond
    (= :done status) "Done"
    (= :failed status) "Failed"
    :else nil))

;; fix
(defn badge [status]
  (cond
    (= :done status) "Done"
    (= :failed status) "Failed"))
```

**Left alone:**

```clojure
;; a real default
(defn badge [status] (cond (= :done status) "Done" :else "Pending"))

;; condp throws without its default
(defn badge [status] (condp = status :done "Done" nil))

;; so does case
(defn badge [status] (case status :done "Done" nil))
```

<details>
<summary>Details</summary>

Why: a `cond` no clause matches falls through to `(cond)`, which its docstring says returns `nil`, so the last clause
adds nothing. It still reads as a default someone chose, though, and every reader has to stop and check that it is not
one. Dropping it leaves only the clauses that decide something, the same reason `(when x y)` reads better than
`(if x y nil)`.

Flagged: the last clause of a `cond` whose test no value can fail, `:else` or any other keyword or `true`, paired with a
literal `nil`. Comments and `#_` forms between the clauses change nothing about which clause runs, so they do not stop
it. clj-kondo's `:cond-else` asks for `:else` over `true` or `:default`; this goes one step further when the value is
`nil`.

Left alone, since the scan cannot vouch that it is core's `cond` or that it is called:

- `condp` and `case`, which throw when nothing matches and need their default, and a `cond` holding only the one clause
- a `cond` the file may take from somewhere else: an ns form that writes the symbol `cond` anywhere but as an `:as` or
  `:as-alias` alias, in an `:exclude`, a `:refer`, a `:refer-macros` or a `:rename`, behind a reader conditional too, or
  has a `:use`, a `:refer :all` or a `:refer-clojure :only`; a second ns form, an `in-ns` or a top-level `require`,
  `use`, `refer`, `refer-clojure`, `load` or `intern`; a `cond` the file declares or defines below the top level, or a
  protocol method named `cond`; and a file with no ns form at all. `clojure.core/cond` and `cljs.core/cond` are core's
  wherever they are written
- a `cond` the namespace defines itself at the top level, from another library through an alias, or a local: a let-like
  or `for` binding, a fn parameter or a named fn's own name, a `:keys`, `:syms` or `:strs` entry, a record field or a
  method parameter
- a list that only looks like a call, even under metadata or a reader conditional: a method a `reify`, `deftype`,
  `defrecord`, `extend-type`, `extend-protocol`, `proxy`, `specify` or `specify!` defines, a `definterface` or
  `defprotocol` signature, a member of `.` or `..`, and a `case` test constant or a list inside one, as in
  `(case x [(cond …)] …)`
- anything quoted, discarded or inside `(comment …)`

</details>

```clojure clj
;; flagged: cond already returns nil when nothing matches
(defn discount [member?]
  (cond member? 10 :else nil))

;; fix
(defn discount [member?]
  (cond member? 10))
```

### Negated test

`negated-test` · default `:warning` · key `:idioms/negated-test` · cleanup — An `if` or `when` whose test is a `not`.

```clojure
;; flagged
(defn retry-label [ready? attempts]
  (if (not ready?) "Waiting" (str attempts " attempts")))

;; in a when
(defn warn! [ready?]
  (when (not ready?)
    (js/console.warn "not ready")))

;; fix
(defn retry-label [ready? attempts]
  (if-not ready? "Waiting" (str attempts " attempts")))

;; in a when
(defn warn! [ready?]
  (when-not ready?
    (js/console.warn "not ready")))
```

**Left alone:**

```clojure
;; not= is no not
(defn differs? [a b] (if (not= a b) :changed :same))

;; a threaded when takes its test from the thread
(defn step [v ready?] (-> v (when (not ready?))))

;; a local not
(defn guarded [not ready?] (when (not ready?) :wait))
```

<details>
<summary>Details</summary>

Why: `if-not` and `when-not` exist for exactly this, and the
[Clojure Style Guide](https://github.com/bbatsov/clojure-style-guide) asks for them over `(if (not ...) ...)` and
`(when (not ...) ...)`. The negation moves into the form's name, so the test reads as written, with one pair of
parentheses less around it. The rewrite behaves the same: the test runs once, the value is the same, and a `recur` stays
in tail position.

Flagged: an `if` with two or three arguments, or a `when` with one or more, whose test is a call of `not` on one
argument. Comments and `#_` forms inside do not stop it. The finding is keyed by `if` or `when`, and the fix is the same
form with `-not` and the test unwrapped.

Left alone, since the scan cannot vouch that the rewrite means the same:

- a test that is no single `not` call: `not=`, `(not a b)`, a bare `not`, or a `not` already under `if-not` or
  `when-not`; a `not` holding a reader conditional, which may read as `(not)` on one platform; and a `not` of an `=`
  that [`negated-equality`](#negated-equality) reports, asking for `not=` and keeping the `if` or `when`
- a step of `->`, `->>`, `some->`, `some->>`, `doto`, `..` or a `cond->` / `cond->>` pair, whose first argument is not
  its test, also under metadata, a reader conditional or a `#?@` splice, and a step of a thread that is itself a step of
  `->`, as the `if` of `(-> m (cond-> flag (if (not x) :a)))`
- an `if`, `when`, `not`, `if-not` or `when-not` that may not be core's: from another library, referred, named anywhere
  in the ns form but as an `:as` alias, bound as a local (a `defui` or `defnc` parameter and an `areduce` result
  included), or defined by the namespace, and every case the [`cond-else-nil`](#cond-else-nil) rule leaves alone for
  `cond`
- anything quoted, discarded or inside `(comment …)`

```clojure clj
;; flagged
(defn require-file! [path]
  (when (not (.exists (clojure.java.io/file path)))
    (throw (ex-info "File missing" {:path path}))))

;; fix
(defn require-file! [path]
  (when-not (.exists (clojure.java.io/file path))
    (throw (ex-info "File missing" {:path path}))))
```

</details>

### Into empty

`into-empty` · default `:warning` · key `:idioms/into-empty` · cleanup — An `into` an empty vector or set literal, which
`vec` or `set` builds by name.

```clojure
;; flagged
(defn tag-ids [tags]
  (into #{} (map :id tags)))

;; into a vector
(defn titles [docs]
  (into [] (map :title docs)))

;; fix
(defn tag-ids [tags]
  (set (map :id tags)))

;; into a vector
(defn titles [docs]
  (mapv :title docs))
```

**Left alone:**

```clojure
;; rows may be an array, which vec would alias
(defn ids [rows] (into [] rows))

;; rows may be a sorted set, which set would keep sorted
(defn ids [rows] (into #{} rows))

;; a transducer
(defn ids [rows] (into [] (map :id) rows))

;; no empty literal
(defn ids [base rows] (into base (map :id rows)))
```

<details>
<summary>Details</summary>

Why: `vec` and `set` say what they build in their name, where `(into [] …)` makes the reader take in a general merge and
an empty literal to see the same thing. For every source the rule accepts, the result has the same elements, in the same
order, and the same type.

Flagged: a two-argument `into` whose target is an empty `[]` or `#{}` literal, comments inside it included. The finding
is keyed by `into` and asks for `vec` or `set`, or for `mapv` or `filterv` where the `vec` would be one that
[`vec-of-map-filter`](#vec-of-map-filter) flags: `(into [] (map f xs))` asks for `(mapv f xs)`.

`into` always builds a new collection, and `vec` and `set` do not quite: `vec` aliases a Java or JavaScript array, so
mutating the array later changes the vector; `set` returns a set it is given as it is, so a sorted set stays sorted; and
neither reads a reducible that only `reduce` can, such as `(r/map f xs)`. So the source has to be a collection literal,
or a call of a core function that returns a seq or a new plain collection: `map`, `filter`, `keep`, `keys`, `vals`,
`concat`, `distinct`, `sort`, `range`, `vector` and the like. `conj` and `merge` are not among them, since given one
argument they return it, nor are `vec` and `set`.

Left alone, since the scan cannot vouch that the rewrite means the same:

- a source that is a local, a host call, a reader conditional, or a function of another library or of the project

- an `into` with a transducer, a target that is not empty or carries metadata, or a `{}` or `()` target
- a step of a thread, which takes its source from the thread
- an `into`, `vec`, `set` or source function that may not be core's: from another library, named in the ns form, bound
  as a local, or defined by the namespace, and every case the [`cond-else-nil`](#cond-else-nil) rule leaves alone for
  `cond`
- anything quoted, discarded or inside `(comment …)`

```clojure clj
;; flagged
(defn file-names [files]
  (into [] (map #(.getName ^java.io.File %) files)))

;; fix
(defn file-names [files]
  (mapv #(.getName ^java.io.File %) files))
```

</details>

### Plus or minus one

`plus-minus-one` · default `:warning` · key `:idioms/plus-minus-one` · cleanup — A `+` or `-` of a literal `1`, which
`inc` or `dec` names.

```clojure
;; flagged
(defn next-page [page]
  (+ page 1))

;; minus one
(defn last-index [items]
  (- (count items) 1))

;; inside an anonymous fn
(defn bump-all [counts]
  (map #(+ % 1) counts))

;; fix
(defn next-page [page]
  (inc page))

;; minus one
(defn last-index [items]
  (dec (count items)))

;; inside an anonymous fn
(defn bump-all [counts]
  (map inc counts))
```

**Left alone:**

```clojure
;; a leading 1 goes before a string, where inc puts it after
(defn next-page [page] (+ 1 page))

;; a double, which inc would not add
(defn half-step [x] (+ x 1.0))

;; arithmetic on numbers, spelled out
(def last-day (+ 30 1))

;; more than one operand
(defn total [a b] (+ a b 1))

;; a threaded step takes its operand from the thread
(defn shift [page offset] (-> page (+ offset 1)))

;; a local inc
(defn next-page [inc page] (+ page 1))
```

In `.clj` files, keep the anonymous function:

```clojure clj
;; flagged
(defn bump-all [counts]
  (map #(+ % 1) counts))

;; fix
(defn bump-all [counts]
  (map #(inc %) counts))
```

<details>
<summary>Details</summary>

Why: `inc` and `dec` name the step, so the reader sees a value move by one without checking the literal, and `#(+ % 1)`
becomes plain `inc`. The rewrite behaves the same: ClojureScript defines `inc` and `dec` as `(+ x 1)` and `(- x 1)`, and
in Clojure the call `(inc x)` runs the same number operation as `(+ x 1)`, overflow checks and `*unchecked-math*`
included. Passing `inc` itself as a value is the one place Clojure differs: under `*unchecked-math*`, `#(+ % 1)` wraps
on overflow where `inc` throws. So the bare function is asked for only in `.cljs` files, and `#(inc %)` elsewhere.

Flagged: a `+` or `-` of exactly two arguments whose second is the literal `1`, also inside a `#(…)`. The finding is
keyed by `+` or `-`, and asks for `inc` or `dec`, or, in a `.cljs` file, for the bare function when the `#(…)` only
passes its argument on.

Left alone, since the scan cannot vouch that the rewrite means the same:

- a leading `1`, as in `(+ 1 x)`: ClojureScript's `+` joins strings, so `(+ 1 "a")` is `"1a"` where `(inc "a")` is
  `"a1"`
- a `1.0`, `1N` or `1M`; an operand that is a number, as in `(range 1 (+ 30 1))`, arithmetic spelled out rather than a
  step; and an operand that is a reader conditional, which may read as nothing on one platform
- a step of a thread, a thread written as a `#(…)` included, as the `+` of `#(-> % (+ a 1))`, which takes its operand
  from the thread
- a `+`, `-`, `inc` or `dec` that may not be core's: from another library, named in the ns form, bound as a local (a
  `letfn` parameter, a `this-as` name and an `are` template name included), or defined by the namespace (declared, a
  protocol method, or defined below the top level included), and every case the [`cond-else-nil`](#cond-else-nil) rule
  leaves alone for `cond`. A macro the scan does not know, such as a `core.match` pattern, can bind a name it cannot see
- anything quoted, discarded or inside `(comment …)`

</details>

### Negated equality

`negated-equality` · default `:warning` · key `:idioms/negated-equality` · cleanup — A `not` of an `=`, which `not=`
names.

```clojure
;; flagged
(defn changed? [before after]
  (not (= before after)))

;; inside an if
(defn label [status]
  (if (not (= status :done)) "Open" "Done"))

;; fix
(defn changed? [before after]
  (not= before after))

;; inside an if
(defn label [status]
  (if (not= status :done) "Open" "Done"))
```

**Left alone:**

```clojure
;; == has no not= of its own
(defn differs? [a b] (not (== a b)))

;; a threaded not takes the thread's value as well
(defn step [ok? a b] (-> ok? (not (= a b))))

;; a local =
(defn changed? [= a b] (not (= a b)))
```

<details>
<summary>Details</summary>

Why: `not=` says in one name what `(not (= …))` spells out in two, and the
[Clojure Style Guide](https://github.com/bbatsov/clojure-style-guide) asks for it. The rewrite behaves the same: core
defines `not=` as `(not (= x y))` for two arguments, `(not (apply = x y more))` for more and `false` for one, in
ClojureScript and in Clojure, so it holds for any arguments.

Flagged: a `not` of one argument, an `=` call of two or more, also inside a `#(…)`. The finding is keyed by `not`, and
the fix is `not=` with the same arguments. An `if` or `when` testing `(not (= a b))` is reported here and not by
[`negated-test`](#negated-test): `(if (not= a b) …)` reads as plainly as `if-not` would. Where this rule leaves the
`not` alone, a `not=` that is not core's for one, `negated-test` still reports the `if` or `when`.

Left alone, since the scan cannot vouch that the rewrite means the same:

- an `=` under metadata or a reader conditional, an `=` of one argument, and a `not` of more than one
- a step of a thread, which takes an argument the `not` does not show
- a `not`, `=` or `not=` that may not be core's: from another library, named in the ns form, bound as a local, or
  defined by the namespace, and every case the [`cond-else-nil`](#cond-else-nil) rule leaves alone for `cond`
- anything quoted, discarded or inside `(comment …)`

```clojure clj
;; flagged
(defn moved? [^java.io.File before ^java.io.File after]
  (not (= (.getCanonicalPath before) (.getCanonicalPath after))))

;; fix
(defn moved? [^java.io.File before ^java.io.File after]
  (not= (.getCanonicalPath before) (.getCanonicalPath after)))
```

</details>

### Unconditional cond threading

`unconditional-cond-threading` · default `:warning` · key `:idioms/unconditional-cond-threading` · cleanup — A `cond->`
or `cond->>` clause whose test is `true`, so its step always runs.

```clojure
;; flagged
(defn start-loading [db reset?]
  (cond-> db
    true (assoc :loading? true)
    true (update :counter inc)
    reset? (dissoc :cache)))

;; cond->>
(defn prepare [xs needs-filter?]
  (cond->> xs
    true (map inc)
    needs-filter? (filter pos?)))

;; fix
(defn start-loading [db reset?]
  (cond-> (-> db
              (assoc :loading? true)
              (update :counter inc))
    reset? (dissoc :cache)))

;; cond->>
(defn prepare [xs needs-filter?]
  (cond->> (map inc xs)
    needs-filter? (filter pos?)))
```

**Left alone:**

```clojure
;; a test that is no literal true
(defn start-loading [db ctx reset?]
  (cond-> db
    (always-true? ctx) (assoc :a 1)
    reset? (dissoc :cache)))

;; a plain thread
(defn start-loading [db] (-> db (assoc :a 1) (update :counter inc)))

;; a threaded cond-> takes its expression from the thread
(defn start-loading [db] (-> db (cond-> true (assoc :a 1))))
```

<details>
<summary>Details</summary>

Why: a `cond->` clause says that a test decides whether its step runs. A `true` test decides nothing, so every reader
has to stop and check that the clause is unconditional. Threading those steps with `->` or `->>` leaves `cond->` with
only the steps a test decides, the same reason [`cond-else-nil`](#cond-else-nil) drops a clause that decides nothing.

Flagged: a `cond->` or `cond->>` with an expression and whole test and step pairs, one of whose tests is the literal
`true`. Comments and `#_` forms between the clauses do not stop it. The finding is keyed by `cond->` or `cond->>`, one
per form however many of its tests are `true`. The steps run in order, so a `true` step after a conditional one keeps
its place: thread the `cond->` into it rather than moving it into the expression.

Left alone, since the scan cannot vouch that the clause always runs or that the rewrite means the same:

- a test that is anything else: `false`, `nil`, a keyword, a quoted `'true`, `true` under metadata, or any symbol or
  call, however sure it looks to pass. A `false` or `nil` test is a mistake of another shape, not a step that always
  runs
- a `cond->` or `cond->>` missing a step for its last test, and one holding a reader conditional among its expression
  and clauses, where a `#?@` splice may move a test into a step's place
- a step of `->`, `->>`, `some->`, `some->>`, `doto`, `..` or another `cond->`, which takes its expression from the
  thread, so it writes whole pairs and the clauses it writes cannot be told apart
- a `cond->`, `cond->>`, `->` or `->>` that may not be core's: from another library, named in the ns form, bound as a
  local, or defined by the namespace at the top level, and every case the [`cond-else-nil`](#cond-else-nil) rule leaves
  alone for `cond`
- anything quoted, discarded or inside `(comment …)`

```clojure clj
;; flagged
(defn file-info [^java.io.File file]
  (cond-> {:name (.getName file)}
    true (assoc :bytes (.length file))
    (.isDirectory file) (assoc :directory? true)))

;; fix
(defn file-info [^java.io.File file]
  (cond-> {:name (.getName file) :bytes (.length file)}
    (.isDirectory file) (assoc :directory? true)))
```

</details>

### Vec of map or filter

`vec-of-map-filter` · default `:warning` · key `:idioms/vec-of-map-filter` · cleanup — A `vec` of a `map` or `filter`
call, which `mapv` or `filterv` builds at once.

```clojure
;; flagged
(defn ids [rows]
  (vec (map :id rows)))

;; a ->> chain ending in vec
(defn active [users]
  (->> users (remove :deleted?) (filter :active?) vec))

;; vec around a ->> chain
(defn names [users]
  (vec (->> users (remove :deleted?) (map :name))))

;; fix
(defn ids [rows]
  (mapv :id rows))

;; a ->> chain ending in vec
(defn active [users]
  (->> users (remove :deleted?) (filterv :active?)))

;; vec around a ->> chain
(defn names [users]
  (->> users (remove :deleted?) (mapv :name)))
```

**Left alone:**

```clojure
;; a transducer
(defn ids [] (vec (map :id)))

;; core has no removev
(defn live [users] (vec (remove :deleted? users)))

;; filterv takes one collection
(defn active [users more] (vec (filter :active? users more)))

;; a map the function binds
(defn ids [map rows] (vec (map :id rows)))

;; the map is the thread's starting value, not a step
(defn ids [rows] (vec (->> (map :id rows))))
```

<details>
<summary>Details</summary>

Why: `(vec (map f xs))` builds a lazy seq only to pour it into a vector, and makes the reader take in two calls to see
one. `mapv` and `filterv` say in one name that the result is a vector, and build it without the seq in between. Both
read their whole collection either way, so the result and the order `f` runs in are the same.

Flagged:

- a `vec` of a `map` with a function and one or more collections, `(vec (map f xs ys))` asking for `(mapv f xs ys)`, or
  of a `filter` with a predicate and one collection
- a `->>` thread whose last two steps are such a `map` or `filter` call, its collection the thread's, and a bare `vec`:
  `(->> xs (map f) vec)` asks for `(->> xs (mapv f))`
- a `vec` of a `->>` thread whose last step is such a call: `(vec (->> xs (remove p) (map f)))` asks for
  `(->> xs (remove p) (mapv f))`

The finding is keyed by `vec`, and its hint spells out the `mapv` or `filterv` call. The `vec` it flags is no step of a
[`nested-call-chain`](#nested-call-chain), so `(vec (filter f (map g xs)))` gets this finding alone, and an
[`into-empty`](#into-empty) of such a call asks for `mapv` or `filterv` directly.

Left alone, since the scan cannot vouch that the rewrite means the same:

- a `remove`, `keep` or any other lazy function, which core has no eager twin for
- a transducer, `(map f)` or `(filter p)`, and a `filter` of more than one collection
- a comment or `#_` form in the `vec` or in the `map` or `filter` call, or anywhere in the thread, which the rewrite
  would lose, and a reader conditional among the call's arguments, or anywhere in a thread the `vec` wraps, which may
  read as nothing on one platform
- a `vec` that is a step of a thread, and a `->>` that is a step of another, which take an argument they do not show; a
  `map` or `filter` that is the thread's starting value, and a `vec` written as `(vec)` or followed by another step
- a `vec`, `map`, `filter`, `mapv`, `filterv` or `->>` that may not be core's: from another library, named in the ns
  form, bound as a local, or defined by the namespace, and every case the [`cond-else-nil`](#cond-else-nil) rule leaves
  alone for `cond`
- anything quoted, discarded or inside `(comment …)`

```clojure clj
;; flagged
(defn directories [files]
  (vec (filter #(.isDirectory ^java.io.File %) files)))

;; fix
(defn directories [files]
  (filterv #(.isDirectory ^java.io.File %) files))
```

</details>

### Bang-prefixed binding

`bang-prefixed-binding` · default `:warning` · key `:idioms/bang-prefixed-binding` · cleanup — Name a binding without a
leading `!`.

```clojure
;; flagged
(let [!open (atom false)]
  @!open)

;; a function parameter
(defn current [!value]
  @!value)

;; a binding inside an anonymous function literal
#(let [!open false]
   !open)

;; fix
(let [open (atom false)]
  @open)

;; a function parameter
(defn current [value]
  @value)
```

**Left alone:**

```clojure
;; side-effecting function names end with !
(defn save-draft! [draft]
  draft)

;; ! alone, inside a name, or in a keyword
(let [! :!open
      not!= true]
  [! not!=])

;; uses do not repeat the binding's finding
(reset! !open true)

;; quoted data
'(let [!open false]
   !open)

;; syntax-quoted code
`(let [!open false]
   ~!open)

;; commented or discarded code
(comment
  (def !open false))
#_(def !ready false)
```

<details>
<summary>Details</summary>

A trailing `!` names a function with side effects, such as `reset!`. A reference does not need a leading `!`: `@open`
already shows the dereference.

Reports names in `let`, `letfn`, `loop`, `binding`, `when-let`, `if-let`, `when-some`, `if-some`, `when-first`, `doseq`,
`for`, `dotimes`, Reagent's `with-let`, `fn`, `defn`, `defn-`, `def` and `defonce`. This includes the optional name of a
`fn`, the name of a `defn` or `defn-`, and bindings in `#(...)` bodies. Parameters in every arity and nested
destructuring count, including `:keys`, `:as` and vectors. Each binding is reported once; an `:or` key binds nothing, so
it adds no finding.

The hint suggests a name:

- "Name it `open`." drops the `!`.
- A binding that holds a ref gets a `-ref` name, such as `root-ref`: its initializer is `use-ref`, `useRef`,
  `create-ref` or `createRef`, or the binding is used in a Hiccup `:ref` prop, such as `[:div {:ref root}]` or
  `[component {:ref #(reset! root %)}]`. Only the props map immediately after a keyword or component symbol counts.
  Quoted, discarded and `comment` bodies, case constants, metadata data and qualified symbols do not count. Neither do
  uses shadowed by another binding. When the same name is bound more than once in a form, including its arities, sibling
  `letfn` functions and nested bindings, ref uses do not suggest a suffix for that name. A binding that shadows the same
  name also keeps the plain-name or clash hint. A ref initializer still gives its own binding a `-ref` name.
- A name that appears anywhere in the binding's form is not suggested, including quoted and qualified symbols (compared
  by their name part). Same-form and enclosing-form binding checks still apply; a ref gets its `-ref` name when that
  name is free, and otherwise the hint asks to pick another name.
- A `:keys`, `:syms` or `:strs` entry names a key too, so the hint adds that renaming it changes the key `:!open`, which
  must be renamed where the map is built. The note preserves the effective key namespace for `:keys` and `:syms`.
  Auto-resolved `::keys`, `::alias/keys`, `#::{...}` and `#::alias{...}` keep the source spelling, such as `::!source`
  or `::alias/!source`; the hint does not resolve the namespace. A `:strs` key is the stringified entry, so
  `{:strs [foo/!source]}` looks up `"foo/!source"`.

When reader-conditional views give different hints for one site, a clash hint takes priority, then a ref hint, then a
plain name. If the hints differ and any view reports a clash or rejects a suffix, the hint asks to pick another name
without suggesting a suffix.

```clojure
;; flagged: the atom holds a DOM node, so the hint suggests root-ref
(let [!root (atom nil)]
  [:div {:ref #(reset! !root %)}])

;; fix
(let [root-ref (atom nil)]
  [:div {:ref #(reset! root-ref %)}])

;; flagged: open is already bound, so the hint asks for another name
(let [open false
      !open (atom open)]
  @!open)

;; fix
(let [open false
      expanded (atom open)]
  @expanded)

;; flagged: step already appears in the form, so the hint asks for another name
(defn advance [!step change]
  (let [step (merge @!step change)]
    (reset! !step step)))

;; fix
(defn advance [state change]
  (let [step (merge @state change)]
    (reset! state step)))
```

There is no general per-rule off-by-default mechanism. This rule runs in the cleanup tier and does not fail a normal
run. Codebases that use the prefix on purpose can [baseline](../baseline.md) existing findings or choose which rules
block with [`:rules`](../severity.md#levels-and-fail-level). Its baseline identity uses the binding pair (name and
initializer), or the entry itself for parameters and destructuring, plus file, top-level name and binding name. Body
edits and edits to other bindings leave it unchanged. Baselines from 0.0.67 or earlier migrate on the next write; see
[baseline identities and migration](../baseline.md#why-baselines-survive-refactors-and-reformats).

```clojure clj
;; flagged
(defonce !ready (atom false))

;; fix
(defonce ready (atom false))
```

</details>

## Idioms options

The `idioms` group reads these keys from `.cljs-patrol/config.edn`:

```clojure
{:idioms {:min-calls 3
          :higher-order-weight 1}}
```

`:min-calls` is the shortest nested chain reported, counted after a wrapper and a call on a literal are set aside. The
default is 3, the threshold most style guides give for reaching for a thread; anything below 2 falls back to it.

`:higher-order-weight` is a positive integer, default 1. Invalid values fall back to 1. A resolved higher-order core
call contributes this weight toward `:min-calls`; other calls contribute 1. The explicit function list is `map`, `mapv`,
`filter`, `filterv`, `remove`, `keep`, `keep-indexed`, `map-indexed`, `mapcat`, `reduce`, `reduce-kv`, `some`, `every?`,
`not-any?`, `sort-by`, `group-by`, `partition-by`, `take-while`, `drop-while` and `run!`. Eligibility still uses the
nested-call rule's data slots and wrapper exclusions. Local functions and functions in other namespaces receive
weight 1. A bonus requires the written symbol's name to occur only at list heads throughout the file. Binding tokens,
function values, imports, renames and quoted uses make the name uncertain. The head must be unqualified, explicitly
`clojure.core` / `cljs.core` qualified, or use an alias whose only target in the file is `clojure.core`. Calls with
reader conditionals or splices anywhere in their arguments receive no bonus. The file-wide arrow and namespace
restrictions under [Short thread](#short-thread) disable bonuses too; weight then acts as 1. Default counting stays
unchanged. `into` with a transducer receives weight 1 too.

`--higher-order-weight N` overrides this config value for one run. Invalid CLI values are usage errors.

```bash
clojure -M:run --higher-order-weight 2 src
```

```clojure
;; config {:idioms {:higher-order-weight 2}}
;; flagged
(distinct (map :country rows))

;; fix
(->> rows (map :country) distinct)

;; left alone: two ordinary calls
(inc (count rows))
```

Set levels with [`:rules` and `:fail-level`](../severity.md#levels-and-fail-level). The current level depends on the
configuration; `--list-rules` shows it beside the default.

## Deprecated settings

`--fail-on` and `:disabled-rules` still work with a warning. Use [rule levels](../severity.md#deprecated-settings) for
new configuration.
