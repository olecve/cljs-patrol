# Comments rules

The rules of the `comments` group: what each one flags and what it deliberately leaves alone. Each rule carries the key
that the baseline uses, and its [tier](../severity.md#tiers).

[← all rule groups](../rules.md) · [← back to the README](../../README.md)

Run this group alone with `--only comments`. It has no settings of its own. Like `docstrings`, `tests`, `layout` and
`idioms`, it reads `.clj` files too under [`--experimental-clj`](../rules.md#experimental-reading-clj-files).

Rules apply to Clojure and ClojureScript. Reading `.clj` requires
[`--experimental-clj`](../rules.md#experimental-reading-clj-files).

## Rules

### Commented-out code

`commented-out-code` · default `:warning` · key `:comments/commented-out-code` · cleanup — A `;` comment holding code
switched off rather than deleted.

```clojure
;; flagged
(defn save [db]
  ;; (js/console.log "saving" db)
  (assoc db :saved? true))

;; fix
(defn save [db]
  (assoc db :saved? true))
```

**Left alone:**

```clojure
;; prose that opens with a parenthesis
(defn save [db]
  ;; (see the save handler) keeps the flag in sync
  (assoc db :saved? true))

;; a shape written to document data
(defn effect [db]
  ;; [:dispatch [::saved args...]]
  {:db db})

;; a REPL example showing its result
(defn double [x]
  ;; (double 2) ;=> 4
  (* 2 x))

;; code kept for the REPL on purpose
(comment
  ;; (save {:id 1})
  (save {}))
```

<details>
<summary>Details</summary>

Code in a comment goes stale while the code around it moves, and version control already keeps what it held. Code kept
on purpose for the REPL belongs in a `(comment …)` form, which this rule does not read.

A comment on a line of its own counts, and consecutive ones at the same column make one block, read as a whole once each
line's `;` markers and the space after them are removed. The block is code when it reads back as Clojure forms, and the
reading is strict, to keep prose out:

- every form in the block is a list, a vector or a map, so prose with a word outside a parenthesis is not code
- one of them is a call, a list headed by a symbol, so a data shape such as `[:div "x"]` is not either
- it holds a call whose head reads as code: an operator, `(= a b)`; a head that is no plain word, such as `defn`, `let`,
  `fn` or `assoc`; a call through an alias the ns form requires, or `js/`; or a head ending in `!` or `?` with arguments
  after it, `(swap! x f)`. Or it holds a `#(…)`, a `#"regex"` or a `::keyword`. A nested form, a deref, a quote, an
  operator between two words or a word ending in `?` alone is as likely a note in parentheses:
  `(returns (nil) when empty)`, `(cc @bob)`, `(draft -> review)`, `(should we cache this?)`
- it holds no placeholder: `...`, `…`, a name ending in `...` such as `args...`, or a lone capital such as `N`
- it holds no word of prose, such as `see`, `the`, `of`, `by`, `e.g.` or `cf.`, and no capitalized word, `(RFC 7231)`; a
  class name, `(catch Exception e …)`, reads as one too
- it holds no `=>`, which marks a REPL example showing a result, and no `,,,`, a placeholder
- the comment just before it, a blank line apart at most, does not end in `:`, as `;; Example:` does

The finding points at the first form in the block, and its baseline identity is every form in it, so two blocks that
open the same way stay apart.

A comment after code on the same line, `(inc x) ; (swap! x f)`, is not read.

</details>

```clojure clj
;; flagged: disabled JVM code belongs in version control
(defn archive [db]
  ;; (assoc db :archived? false)
  (assoc db :archived? true))

;; fix
(defn archive [db]
  (assoc db :archived? true))
```

### Restating comment

`restating-comment` · default `:warning` · key `:comments/restating-comment` · cleanup — A one-line comment that says in
words what the next line does.

```clojure
;; flagged
(defn tagged [db]
  ;; Fetch tagged documents
  (fetch-tagged-documents db))

;; fix
(defn tagged [db]
  (fetch-tagged-documents db))
```

**Left alone:**

```clojure
;; a reason the line cannot give
(defn tagged [db]
  ;; Fetch documents again because the cache is stale
  (fetch-tagged-documents db))

;; a label naming the group after it
(def palette
  ;; Button pin
  {:button-pin-pinned "#EF4444"})
```

<details>
<summary>Details</summary>

A comment on a line of its own, with no other comment line next to it, is read against the source line right after it.
It restates that line when:

- it opens with an action verb, such as `create`, `fetch`, `get`, `delete`, `update`, `parse` or `sort`, in any form, so
  a label naming what follows, `;; Button pin` or `;; Personal settings`, is left alone
- it holds six words at most, and no parenthesis, bracket, `#`, `=`, `?`, `:`, backtick or URL
- every word after the verb, `the`, `a`, `of` and the like aside, is a word of the next line's symbols, plurals and verb
  forms folded: `;; Create a project` above `project (post-project {:title "x"})`. Its strings and keywords do not
  count, since they say what the code handles rather than what it does. A reason or a condition brings words the line
  does not hold, so a comment giving one is left alone
- the next line opens no definition or data entry, `(defn …)`, `(def …)`, `(rf/reg-event-fx …)`, `[…]` or `:key …`: a
  comment there is a label naming what follows, `;; Filter panel` above `(defn filter-panel …)`

The finding's baseline identity is the comment and the line after it, so two `;; Create a project` comments in one file
stay apart when the lines they sit on differ.

```clojure clj
;; flagged
(defn read-settings [path]
  ;; Create a reader
  (with-open [reader (clojure.java.io/reader path)]
    (read (java.io.PushbackReader. reader))))

;; fix
(defn read-settings [path]
  (with-open [reader (clojure.java.io/reader path)]
    (read (java.io.PushbackReader. reader))))
```

</details>

### Bare see pointer

`bare-see-pointer` · default `:off` · key `:comments/bare-see-pointer` · cleanup — A comment that only points to a
symbol called in the form right below it.

**Opt-in.** There is little evidence yet of how often these pointers occur. Projects can turn the rule on with
`{:rules {:comments/bare-see-pointer :warning}}`. See [opt-in rules](../severity.md#opt-in-rules).

```clojure clj
;; config {:rules {:comments/bare-see-pointer :warning}}
;; flagged
(defn can-edit? [user doc]
  ;; See `permissions/editor?`.
  (permissions/editor? user doc))

;; fix
(defn can-edit? [user doc]
  (permissions/editor? user doc))
```

**Left alone:**

```clojure
;; the comment explains which part of the policy matters
(defn can-edit? [user doc]
  ;; See `permissions/editor?` for how inherited roles count.
  (permissions/editor? user doc))

;; the symbol is passed as a value
(defn editors [users]
  ;; See `permissions/editor?`.
  (filter permissions/editor? users))

;; the call is in a later form
;; See `permissions/editor?`.
(def edit-roles #{:owner :editor})
(defn can-edit? [user]
  (permissions/editor? user))
```

<details>
<summary>Details</summary>

Delete the pointer when the call already names its target. The whole own-line comment block must read `See <symbol>`.
“See” can use any capitalization. Backticks around the symbol and a final period are optional. The call must be in the
form right below the block, and start within eight source lines after it. A blank line or another comment between them,
or a reader conditional as that form, leaves the pointer alone, and so does a comment line that continues, in the same
column, a comment at the end of a line of code. A `#(…)` literal counts as a call. The call head must match the symbol
exactly as written, including its case and namespace or alias. A comment that starts on the line of an opening bracket,
as in `[;; See x/y`, is left alone.

Checking whether all the comment's words appear in nearby code also catches explanations that use the code's vocabulary.
A trailing “see” pointer can give a source for a decision, and a frame such as “How long” can explain what a value
measures. These broader checks flag useful comments too often.

</details>

Set levels with [`:rules` and `:fail-level`](../severity.md#levels-and-fail-level). The current level depends on the
configuration; `--list-rules` shows it beside the default.
