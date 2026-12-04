(ns cljs-patrol.heads
  "What the head of a form names: core's var, a library's, or a local.

  A rule matching a form by its head's bare name reads a look-alike as the real thing,
  Schema's `defn` with a `:- [schema]` return before its parameters as core's. Here a
  head resolves through the ns form's aliases and refers, and an unqualified name counts
  as core's only when neither the ns form nor a binding around it may shadow it."
  (:require
   [cljs-patrol.parser :as parser]
   [clojure.string :as str]
   [rewrite-clj.node :as n]
   [rewrite-clj.zip :as z])
  (:import
   (java.util IdentityHashMap)))

(defn code-forms
  "Return the child nodes of node that are code: no whitespace, comment or `#_` form."
  [node]
  (remove #(or (n/whitespace-or-comment? %) (= :uneval (n/tag %))) (n/children node)))

(defn site
  "Return the outermost of loc and what wraps it without changing it: metadata, a reader conditional."
  [loc]
  (let [parent (z/up loc)]
    (cond
      (= :meta (some-> parent z/tag)) (recur parent)
      (= :reader-macro (some-> parent z/up z/tag)) (recur (z/up parent))
      :else loc)))

(defn parent-head
  "Return the name of the symbol heading the list or `#(…)` loc's site sits in, or nil."
  [loc]
  (let [parent (z/up (site loc))]
    (when (contains? #{:list :fn} (some-> parent z/tag))
      (some-> parent z/down parser/sym-name))))

(def ^:private let-like-heads
  "Forms whose first argument is a vector of binding pairs."
  #{"let" "let*" "loop" "loop*" "when-let" "if-let" "when-some" "if-some" "when-first"
    "binding" "with-open" "with-redefs" "with-let" "with-local-vars" "doseq" "for" "dotimes"
    "go-loop"})

(def ^:private fn-like-heads #{"fn" "fn*" "defn" "defn-" "defmacro" "defmethod"})

(defn token-value
  "Return the value a token node holds, or nil for any other node."
  [node]
  (when (= :token (n/tag node))
    (try (n/sexpr node) (catch Exception _ nil))))

(defn- keys-entry?
  "True when node is the key of a destructuring map entry naming its locals: `:keys`, `:syms`, `:strs`."
  [node]
  (let [value (token-value node)]
    (and (keyword? value) (contains? #{"keys" "syms" "strs"} (name value)))))

(defn- unwrap-meta-node
  "Return the value a `:meta` node wraps, or node itself."
  [node]
  (if (= :meta (some-> node n/tag))
    (recur (last (code-forms node)))
    node))

(defn binding-names
  "Return the names node binds when it sits on the binding side, at any depth.

  An unqualified symbol, and every symbol or keyword in the vector of a `:keys`, `:syms`
  or `:strs` entry, `{:keys [:cond app/id]}` binding `cond` and `id`."
  ([node] (binding-names node code-forms))
  ([node children]
   (letfn [(keyed-names [vector-node]
             (keep #(let [value (token-value (unwrap-meta-node %))]
                      (when (or (symbol? value) (keyword? value)) (name value)))
                   (children vector-node)))
           (names [node]
             (cond
               (= :token (n/tag node))
               (let [value (token-value node)]
                 (when (and (symbol? value) (nil? (namespace value))) [(name value)]))

               (= :map (n/tag node))
               (->> (children node)
                    (partition-all 2)
                    (mapcat (fn [[k v]]
                              (cond
                                (= :or (token-value k)) nil
                                (= :as (token-value k)) (some-> v names)
                                (and (keys-entry? k) (= :vector (some-> v n/tag))) (keyed-names v)
                                :else (names k)))))

               (= :meta (n/tag node))
               (some-> node children last names)

               (n/inner? node)
               (mapcat names (children node))))]
     (set (names node)))))

(defn- binding-sides
  "Return the binding-side nodes of a binding vector, `:let` modifiers included."
  [vector-node]
  (let [elements (vec (code-forms vector-node))]
    (->> (range 0 (count elements) 2)
         (mapcat (fn [i]
                   (let [binding-node (nth elements i)
                         value-node (get elements (inc i))]
                     (if (and (= :let (try (n/sexpr binding-node) (catch Exception _ nil)))
                              (= :vector (some-> value-node n/tag)))
                       (binding-sides value-node)
                       [binding-node])))))))

(defn unwrap-meta
  "Return the value a `:meta` node wraps, or loc itself.
  `(defn f ^:static [a b] …)` reads as a parameter list with something in front of it,
  and the parameters bind whether or not anything is attached to them."
  [loc]
  (loop [current loc]
    (if (= :meta (some-> current z/tag))
      (recur (some-> current z/down z/rightmost))
      current)))

(defn- arity-list-node? [node children]
  (and (= :list (n/tag node))
       (= :vector (some-> (first (children node)) unwrap-meta-node n/tag))))

(defn- arity-nodes
  "Return the arities among `forms`, the forms after a fn-like form's head.

  A single arity is its parameter vector: the first vector, after a name, a docstring,
  an attr map or a Rum mixin such as `(rum/local 0 ::n)`. A multi-arity form gives a list
  per arity, whose first child is that arity's parameters. A vector in a body, the return
  of a Hiccup view, is never a parameter list, since the parameters come before the body."
  ([forms] (arity-nodes forms code-forms))
  ([forms children]
   (loop [remaining (seq forms)]
     (let [form (first remaining)]
       (cond
         (nil? remaining) []
         (= :vector (n/tag (unwrap-meta-node form))) [form]
         (arity-list-node? form children) (filter #(arity-list-node? % children) remaining)
         :else (recur (next remaining)))))))

(defn arities
  "Return `{:params … :body […]}` for each arity of a function form, from `start`, the loc after its head.
  The arities are those [[arity-nodes]] finds; the body holds the forms after the parameters, in order."
  ([start] (arities start parser/written-child-locs))
  ([start children]
   (let [sites (IdentityHashMap.)
         _ (doseq [loc (take-while some? (iterate z/right start))]
             (.put sites (z/node loc) true))
         forms (filter #(.containsKey sites (z/node (site %)))
                       (children (z/up start)))
         nodes (fn [node] (map z/node (children (z/of-node* node))))]
     (for [opening (arity-nodes (map z/node forms) nodes)
           :let [loc (first (filter #(identical? opening (z/node %)) forms))
                 params (if (= :list (n/tag opening)) (first (children loc)) loc)]]
       {:params (unwrap-meta params)
        :body (parser/right-siblings params)}))))

(defn- parameter-vectors
  "Return the parameter vectors of a fn-like form from its arguments, those [[arity-nodes]] finds.
  A `defmethod` has its dispatch value first, which may be a vector too."
  [head-name arguments]
  (->> (if (= "defmethod" head-name) (drop 2 arguments) arguments)
       arity-nodes
       (map #(unwrap-meta-node (if (= :list (n/tag %)) (first (code-forms %)) %)))))

(defn- names-bound-by
  "Return the names list-node binds for its body.

  Let-like bindings, the names and parameters of a `letfn`'s functions, the parameters of a
  fn or a function-defining `def`-headed form, a `defui` or `defnc` as much as a `defn`, a named fn's own
  name, the fields of a `deftype` or `defrecord`, the name of a `catch`, `as->` or
  `this-as`, the template names of an `are`, and the index and result of an `amap` or
  `areduce`. An `as->` that is a step of a thread has its name first, so either of its first
  two symbols counts. A comment or `#_` form among them changes nothing they bind."
  [list-node]
  (let [[head & arguments] (code-forms list-node)
        head-name (when (= :token (some-> head n/tag))
                    (some-> (try (n/sexpr head) (catch Exception _ nil)) name))]
    (cond
      (contains? let-like-heads head-name)
      (some->> arguments first binding-sides (mapcat binding-names) set)

      (= "letfn" head-name)
      (some->> arguments first code-forms
               (mapcat #(let [[fn-name & fn-arguments] (code-forms %)]
                          (concat (some-> fn-name binding-names)
                                  (mapcat binding-names (parameter-vectors "fn" fn-arguments)))))
               set)

      (or (contains? fn-like-heads head-name)
          (and (some-> head-name (str/starts-with? "def"))
               (not (contains? #{"def" "defonce"} head-name))))
      (cond-> (->> (parameter-vectors head-name arguments)
                   (mapcat binding-names)
                   set)
        (and (= "fn" head-name) (= :token (some-> arguments first n/tag)))
        (into (binding-names (first arguments))))

      (= "catch" head-name)
      (some-> (nth arguments 1 nil) binding-names)

      (= "as->" head-name)
      (->> (take 2 arguments)
           (filter #(= :token (n/tag %)))
           (mapcat binding-names)
           set)

      (= "this-as" head-name)
      (some-> (first arguments) binding-names)

      (= "are" head-name)
      (some-> (first arguments) binding-names)

      (contains? #{"amap" "areduce"} head-name)
      (->> (take 2 (rest arguments))
           (mapcat binding-names)
           set))))

(def ^:private method-defining-heads
  "Forms whose lists define methods: a list's head names the method, and its vector the parameters."
  #{"reify" "deftype" "defrecord" "extend-type" "extend-protocol" "proxy" "specify" "specify!"
    "definterface" "defprotocol"})

(defn method-definition?
  "True when loc is a list defining a method, not a call: `(toString [_] …)` in a `reify`."
  [loc]
  (and (= :list (z/tag loc))
       (contains? method-defining-heads (parent-head loc))))

(defn- method-parameter-names
  "Return the names a method definition binds for its body, one arity or several."
  [loc]
  (->> (code-forms (z/node loc))
       rest
       (parameter-vectors "fn")
       (mapcat binding-names)
       set))

(defn- binds-name?
  "True when the form at loc binds the unqualified name for what it holds."
  [loc unqualified-name ns-info]
  (let [platform (:reader-platform ns-info)
        ^IdentityHashMap cache @(parser/file-state [::binding-names platform] (IdentityHashMap.))
        written (z/node loc)
        names (if (.containsKey cache written)
                (.get cache written)
                (let [node (if platform (parser/platform-node written platform) written)
                      names (into (or (when (contains? #{:list :fn} (z/tag loc)) (names-bound-by node)) #{})
                                  (when (method-definition? loc) (method-parameter-names (z/of-node* node))))]
                  (.put cache written names)
                  names))]
    (contains? names unqualified-name)))

(defn locally-bound?
  "True when a form enclosing loc binds the unqualified name, so it is a local and not a var.

  Every binding form above loc is read, whatever part of it loc sits in: a local that shadows
  `filter` in one branch is reason enough to vouch for no `filter` there."
  ([loc unqualified-name] (locally-bound? loc unqualified-name nil))
  ([loc unqualified-name ns-info]
   (if (:platform-ns-info ns-info)
     (boolean (some #(locally-bound? loc unqualified-name %) (parser/ns-infos-at loc ns-info)))
     (boolean (some #(binds-name? % unqualified-name ns-info) (take-while some? (iterate z/up (z/up loc))))))))

(defn bound-below?
  "True when a form between loc and `ancestor` binds the unqualified name, `ancestor` itself left out.
  A `let` inside a function that rebinds one of its parameters is such a form."
  [loc ancestor unqualified-name]
  (boolean (some #(binds-name? % unqualified-name nil)
                 (take-while #(and (some? %) (not (identical? (z/node %) (z/node ancestor))))
                             (iterate z/up (z/up loc))))))

(defn core-name-shadowed?
  "True when the ns form may take the unqualified name from somewhere other than core."
  [{:keys [shadowed-core platform-ns-info]} unqualified-name]
  (if platform-ns-info
    (boolean (some #(core-name-shadowed? % unqualified-name) (vals platform-ns-info)))
    (or (= :all shadowed-core)
        (contains? shadowed-core unqualified-name))))

(def ^:private special-forms
  "Forms no ns form or binding can shadow: the compiler reads them before any var or local."
  #{"." "case*" "catch" "def" "deftype*" "defrecord*" "do" "finally" "fn*" "if" "js*" "let*"
    "letfn*" "loop*" "new" "ns*" "quote" "recur" "set!" "throw" "try" "var"})

(defn- interop-name?
  "True when `head-name` calls a method, `.method`, or a constructor, `Class.`."
  [head-name]
  (and (not (contains? #{"." ".."} head-name))
       (or (str/starts-with? head-name ".")
           (str/ends-with? head-name "."))))

(defn- normalize-core [resolved]
  (if (= "clojure.core" (some-> resolved namespace))
    (symbol "cljs.core" (name resolved))
    resolved))

(defn- resolve-head-with
  "Return the symbol [[resolve-head]] reads the head of `loc` as, asking `core-name?` about a bare name.

  `core-name?` is asked only of an unqualified name nothing else decides: no special form, no
  alias or refer, no interop, and no name the ns form may shadow."
  [loc ns-info core-name? candidates bound?]
  (let [head (some-> loc z/down)
        head-name (parser/sym-name head)
        head-str (some-> head parser/raw)
        bare? (= head-name head-str)
        imported (when head-name
                   (or
                    (when (or (seq (:macro-aliases ns-info))
                              (seq (:macro-refers ns-info))
                              (seq (:macro-refer-alls ns-info)))
                      (parser/resolve-full-symbol head-str
                                                  {:aliases (:macro-aliases ns-info)
                                                   :refers (:macro-refers ns-info)
                                                   :refer-names (:macro-refer-names ns-info)
                                                   :refer-alls (:macro-refer-alls ns-info)}
                                                  candidates))
                    (parser/resolve-full-symbol head-str ns-info candidates)))
        resolved (when head-name
                   (or (when (and bare? (contains? special-forms head-name))
                         (symbol "cljs.core" head-name))
                       (when (and bare?
                                  (or (nil? candidates) (contains? candidates (normalize-core imported)) (core-name? head-name))
                                  (bound? head-name))
                         (symbol head-str))
                       imported
                       (when-not (or (not bare?)
                                     (interop-name? head-name)
                                     (core-name-shadowed? ns-info head-name)
                                     (not (core-name? head-name)))
                         (symbol "cljs.core" head-name))
                       (symbol head-str)))]
    (normalize-core resolved)))

(defn- consistent-head [loc ns-info resolve-in]
  (let [resolved (seq (map resolve-in (parser/ns-infos-at loc ns-info)))]
    (when (and resolved (apply = resolved))
      (first resolved))))

(defn resolve-head
  "Return the fully qualified symbol the form at `loc` opens with, core's read as `cljs.core`.

  The head resolves through macro aliases and refers first, then regular imports. An
  unqualified name nothing refers is core's unless the ns form or a binding around the form
  may shadow it, so Schema's `defn`, which writes a return schema before its parameters, is
  never read as core's. A special form is core's always, and an interop head such as
  `.method` or `Class.` never. Any other symbol is returned as written, and a head that is
  no symbol gives nil. A shared written head resolves only when its active platforms agree,
  so a rewrite cannot change a different var on the other platform.

  Given `candidates`, a set of fully qualified symbols, the symbol is returned only when it is
  one of them, and nil otherwise. The bindings around the form are then read only for a name
  whose core var or import is a candidate, which is what makes this arity the cheap one for a caller
  matching a few forms. Pass `bound?` when the caller already knows how to test whether a
  bare name is in scope at this call."
  ([loc ns-info]
   (if (:platform-ns-info ns-info)
     (consistent-head loc ns-info (fn [info] (resolve-head-with loc info (constantly true) nil #(locally-bound? loc % info))))
     (resolve-head-with loc ns-info (constantly true) nil #(locally-bound? loc % ns-info))))
  ([loc ns-info candidates]
   (resolve-head loc ns-info candidates nil))
  ([loc ns-info candidates bound?]
   (let [resolve-in (fn [info]
                      (let [resolved (resolve-head-with loc info #(contains? candidates (symbol "cljs.core" %)) candidates (or bound? #(locally-bound? loc % info)))]
                        (when (contains? candidates resolved) resolved)))]
     (if (:platform-ns-info ns-info)
       (consistent-head loc ns-info resolve-in)
       (resolve-in ns-info)))))
