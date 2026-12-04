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

(def ^:private method-defining-heads
  "Forms whose lists define methods: a list's head names the method, and its vector the parameters."
  #{"reify" "deftype" "defrecord" "extend-type" "extend-protocol" "proxy" "specify" "specify!"
    "definterface" "defprotocol"})

(defn method-definition?
  "True when loc is a list defining a method, not a call: `(toString [_] …)` in a `reify`."
  [loc]
  (and (= :list (z/tag loc))
       (contains? method-defining-heads (parent-head loc))))

(declare resolve-head)

(def shadowed
  "Opaque lexical binding sentinel, retaining the value exposed by Hiccup's original lookup."
  :cljs-patrol.hiccup/shadowed)

(def map-binding-heads
  "Binding forms whose `[name init]` pairs we read a literal map out of.
  All of them bind left to right and shadow what encloses them, so the nearest
  binding of a symbol is the one that reaches the usage."
  #{"let" "let*" "when-let" "if-let" "when-some" "if-some"})

(def ^:private then-branch-binding-heads
  "Binding forms whose binding reaches only one of their branches.
  In the else branch the symbol is whatever an enclosing scope says it is, so the
  search has to carry on past the form rather than answer from its binding."
  #{"if-let" "if-some"})

(def opaque-pair-binding-heads
  "Forms with ordered binding pairs whose values are unknown to the props reader."
  #{"loop" "loop*" "go-loop" "dotimes" "when-first" "with-let" "binding" "with-open" "with-local-vars"})

(def parameter-binding-heads
  "Forms whose parameter vectors bind symbols for the body that follows.
  A `deftype` / `defrecord` field vector binds for every method of the type, so it
  reaches a Hiccup vector the same way a parameter list does."
  #{"fn" "fn*" "defn" "defn-" "defmethod" "defmacro" "deftype" "defrecord"})

(def ^:private method-holder-heads
  "Forms whose bodies are `(name [params] …)` method implementations.
  A method's parameter vector binds for its body exactly as a `fn`'s does, and
  `this` plus the arguments routinely carry the same names as a surrounding `let`."
  #{"reify" "specify" "specify!" "deftype" "defrecord" "definterface"
    "extend-type" "extend-protocol" "proxy"})

(def symbol-binding-heads
  "Forms binding one symbol written a fixed number of children after the head.
  `(catch js/Error error …)`, `(as-> expr name …)` and `(this-as me …)` each bind a
  name no binding vector holds, and each shadows the body that follows."
  {"catch" 1
   "as->" 1
   "this-as" 0})

(def ^:private parameter-list-offsets
  "Children to skip after the head before a parameter vector can appear.
  Only `defmethod` can put a vector — its dispatch value — before the parameters."
  {"defmethod" 2})

(defn unqualified-symbol-name
  "Return the name of a bare symbol token, or nil for anything else.
  A qualified symbol names something another namespace binds, which no local
  binding form can shadow, so `ui/props` must not answer to a local `props`."
  [loc]
  (let [symbol-name (parser/sym-name loc)]
    (when (and symbol-name (= symbol-name (parser/raw loc)))
      symbol-name)))

(defn same-node? [a b]
  (boolean (and a b (identical? (z/node a) (z/node b)))))

(defn same-site? [a b]
  (and a b (same-node? (site a) (site b))))

(defn parameter-vectors
  "Return the vectors binding parameters in a fn-like form, one per arity, read by [[arities]]."
  [list-loc ns-info]
  (let [^IdentityHashMap cache @(parser/file-state [::parameter-vectors (:reader-platform ns-info)] (IdentityHashMap.))
        node (z/node list-loc)]
    (or (.get cache node)
        (let [head (z/down list-loc)
              start (-> list-loc parser/written-child-locs rest
                        (nth (get parameter-list-offsets (some-> head parser/sym-name) 0) nil))
              params (vec (keep :params (arities start #(parser/platform-child-locs % ns-info))))]
          (.put cache node params)
          params))))

(defn- platform-binding-branch [loc ns-info]
  (when (parser/reader-conditional-kind loc)
    (parser/reader-conditional-branch loc #{(str ":" (name (or (:reader-platform ns-info) :cljs)))})))

(defn platform-binding-names [loc ns-info]
  (binding-names (z/node loc) #(map z/node (parser/platform-child-locs (z/of-node* %) ns-info))))

(defn binding-pairs [bindings ns-info]
  (partition-all 2 (parser/platform-child-locs bindings ns-info)))

(defn before-binding? [cut [form init]]
  (not (or (same-site? form cut) (same-site? init cut))))

(defn- bound-init
  "Return the init a let-style binding vector binds symbol-name to.

  `shadowed` when a destructuring form binds it instead, nil when it is not bound
  here. Pairs from `cut` — the binding the usage itself sits in — on are not in scope
  yet, and the last binding left of it wins."
  [bindings-loc symbol-name cut ns-info]
  (->> (binding-pairs bindings-loc ns-info)
       (take-while (partial before-binding? cut))
       (reduce (fn [found [form init]]
                 (cond
                   (or (= symbol-name (unqualified-symbol-name form))
                       (and (parser/sym-name form) (= symbol-name (parser/raw form)))) init
                   (contains? (platform-binding-names form ns-info) symbol-name) shadowed
                   :else found))
               nil)))

(defn enclosing-child [loc parent]
  (loop [child loc]
    (when child
      (if (same-node? parent (z/up child))
        child
        (recur (z/up child))))))

(defn binding-cut [bindings usage ns-info]
  (when-let [child (enclosing-child usage bindings)]
    (if-let [branch (platform-binding-branch child ns-info)]
      (if (= "?@" (parser/reader-conditional-kind child))
        (recur branch usage ns-info)
        branch)
      child)))

(defn- comprehension-init [bindings symbol-name cut usage ns-info]
  (let [[clauses [[modifier init]]] (split-with (partial before-binding? cut) (binding-pairs bindings ns-info))]
    (or (when (and (same-node? init cut) (= ":let" (parser/raw modifier)))
          (let [bindings (unwrap-meta init)]
            (bound-init bindings symbol-name (binding-cut bindings usage ns-info) ns-info)))
        (reduce (fn [found [form value]]
                  (case (parser/raw form)
                    ":let" (or (bound-init (unwrap-meta value) symbol-name nil ns-info) found)
                    (":when" ":while") found
                    (if (contains? (platform-binding-names form ns-info) symbol-name)
                      shadowed
                      found)))
                nil
                clauses))))

(defn- fn-like-head?
  "True for a head that plausibly defines a function, and so binds a parameter list.

  Only the name can say so: `[props on-select]` and the Reagent `[photo-props alt]`
  in `(if wide? [wide-photo props] [:img props])` are the same vector of symbols, so
  reading contents alone would take an `if` arm for a parameter list and abandon a
  name it could have resolved. A macro naming itself neither `def…` nor `…fn…` —
  `(component [props] …)` — is left unread rather than read wrongly: a var then
  answers for a parameter only when one of that exact name is defined in the file."
  [head-name]
  (and head-name
       (or (str/starts-with? head-name "def")
           (str/includes? head-name "fn"))))

(defn- parameter-list?
  "True when a vector holds binding forms rather than data."
  [vector-loc ns-info]
  (every? (fn [element]
            (let [value (unwrap-meta element)]
              (or (contains? #{:map :vector} (z/tag value))
                  (some? (unqualified-symbol-name value)))))
          (parser/platform-child-locs vector-loc ns-info)))

(defn- unknown-form-parameters
  "Return the parameter lists a fn-like form binds for the body holding `child`.

  A form that defines a function is the dangerous case: reading it as binding nothing
  lets a var of the same name answer for what is really a parameter. Its vectors count
  except the one the usage itself sits in, which is the form's body, and except those
  holding something no parameter list holds, which are data it was handed."
  [list-loc child ns-info]
  (->> (parameter-vectors list-loc ns-info)
       (remove #(same-node? % child))
       (filter #(parameter-list? % ns-info))))

(defn- letfn-spec-holder? [holder]
  (when (= :vector (some-> holder z/tag))
    (let [site (site holder)]
      (if (= "?@" (parser/reader-conditional-kind site))
        (recur (z/up site))
        (= "letfn" (some-> site z/up z/down parser/sym-name))))))

(defn- method-form?
  "True when list-loc is a `(name [params] …)` method inside a form that holds methods.
  Its head is the method name rather than anything we can recognize on its own, so
  the enclosing form is what identifies it."
  [list-loc]
  (let [holder (z/up list-loc)]
    (and (some? (some-> list-loc z/down parser/sym-name))
         (or (and (= :list (some-> holder z/tag))
                  (contains? method-holder-heads (some-> holder z/down parser/sym-name)))
             (letfn-spec-holder? holder)))))

(defn in-scope-branch?
  "True when child is a branch the binding of a binding form reaches.
  Only `if-let` and `if-some` leave one out: their else branch runs with the symbol
  unbound, so a binding there is not the one the usage sees."
  [head-name child binding-site then-branch]
  (or (not (contains? then-branch-binding-heads head-name))
      (same-site? child binding-site)
      (same-site? child then-branch)))

(defn- threaded-as-step? [loc]
  (let [site (site loc)
        parent (z/up site)
        [head _ & steps] (parser/written-child-locs parent)]
    (and (contains? #{"->" "some->"} (some-> head parser/sym-name))
         (some #(same-node? site %) steps))))

(defn- ordered-binding-names [loc ns-info]
  (let [loc (unwrap-meta loc)
        children (parser/platform-child-locs loc ns-info)]
    (case (z/tag loc)
      :map (mapcat (fn [[key value]]
                     (let [kw (when (parser/kw-node? key) (z/sexpr key))]
                       (cond
                         (= :or kw) nil
                         (= :as kw) (ordered-binding-names value ns-info)
                         (and kw (contains? #{"keys" "syms" "strs"} (name kw)))
                         (map #(name (z/sexpr %)) (parser/platform-child-locs value ns-info))
                         :else (ordered-binding-names key ns-info))))
                   (partition 2 children))
      :vector (mapcat #(ordered-binding-names % ns-info) children)
      (when-let [name (unqualified-symbol-name loc)] [name]))))

(defn default-binds? [form usage symbol-name ns-info]
  (when (= :map (some-> form unwrap-meta z/tag))
    (let [form (unwrap-meta form)
          defaults (some (fn [[key value]] (when (= ":or" (parser/raw key)) value))
                         (binding-pairs form ns-info))
          default-name (some (fn [[key value]]
                               (when (or (same-node? usage value) (enclosing-child usage value))
                                 (unqualified-symbol-name key)))
                             (when defaults (binding-pairs defaults ns-info)))]
      (and default-name
           (some #{symbol-name} (take-while #(not= default-name %) (ordered-binding-names form ns-info)))))))

(defn- parameters-bind? [params usage symbol-name ns-info]
  (let [cut (binding-cut params usage ns-info)
        owner (z/up (site params))
        child (enclosing-child usage owner)]
    (and (or cut (some #(same-site? child %) (parser/right-siblings (site params))))
         (or (default-binds? cut usage symbol-name ns-info)
             (->> (parser/platform-child-locs params ns-info)
                  (take-while #(not (same-site? % cut)))
                  (some #(contains? (platform-binding-names % ns-info) symbol-name)))))))

(defn binder-lookup
  "Look up symbol-name in the bindings one enclosing form makes.
  `child` is the form's own child the usage descends from. A usage inside the binding
  vector sees only bindings to its left."
  [list-loc child usage symbol-name ns-info]
  (let [[head & args] (parser/platform-child-locs list-loc ns-info)
        head-name (some-> head parser/sym-name)
        [binding-site then-branch] args
        bindings (unwrap-meta binding-site)
        binding-vector? (= :vector (some-> bindings z/tag))
        cut (when (and binding-vector? (same-site? child binding-site))
              (binding-cut bindings usage ns-info))]
    (cond
      (and binding-vector?
           (or (contains? map-binding-heads head-name)
               (and ns-info (resolve-head list-loc ns-info #{'reagent.core/with-let}))))
      (when (in-scope-branch? head-name child binding-site then-branch)
        (if (default-binds? cut usage symbol-name ns-info)
          shadowed
          (bound-init bindings symbol-name cut ns-info)))

      (and binding-vector? (contains? #{"for" "doseq"} head-name))
      (comprehension-init bindings symbol-name cut usage ns-info)

      (and binding-vector? (contains? opaque-pair-binding-heads head-name))
      (when (bound-init bindings symbol-name cut ns-info) shadowed)

      (and binding-vector? (= "with-redefs" head-name))
      (when (and (not (same-site? child binding-site)) (bound-init bindings symbol-name nil ns-info))
        shadowed)

      (and binding-vector? (= "letfn" head-name))
      (when (some #(= symbol-name (some->> % unwrap-meta parser/written-child-locs
                                           first unwrap-meta unqualified-symbol-name))
                  (parser/platform-child-locs bindings ns-info))
        shadowed)

      (and binding-vector? (= "are" head-name) (same-site? child then-branch))
      (when (contains? (platform-binding-names bindings ns-info) symbol-name)
        shadowed)

      (contains? #{"amap" "areduce"} head-name)
      (let [[_ index result & body] args]
        (when (and (some #(= symbol-name (unqualified-symbol-name %)) [index result])
                   (some #(same-site? child %) (if (= "areduce" head-name) (rest body) body)))
          shadowed))

      (contains? symbol-binding-heads head-name)
      (let [offset (if (and (= "as->" head-name) (threaded-as-step? list-loc))
                     0
                     (get symbol-binding-heads head-name))
            [bound & body] (drop offset args)]
        (when (and (= symbol-name (unqualified-symbol-name bound))
                   (some #(same-site? child %) body))
          shadowed))

      (or (contains? parameter-binding-heads head-name) (method-form? list-loc))
      (when (or (and (contains? #{"fn" "fn*"} head-name)
                     (= symbol-name (unqualified-symbol-name bindings)))
                (some (fn [params]
                        (let [owner (z/up (site params))]
                          (and (or (same-node? owner list-loc) (same-site? owner child))
                               (parameters-bind? params usage symbol-name ns-info))))
                      (parameter-vectors list-loc ns-info)))
        shadowed)

      (fn-like-head? head-name)
      (when (some #(parameters-bind? % usage symbol-name ns-info) (unknown-form-parameters list-loc child ns-info))
        shadowed))))

(defn lexically-bound-value
  "Return the zloc an enclosing binding form binds symbol-name to.

  `shadowed` when a form binds the name to something we cannot read, nil when no
  enclosing form binds it at all — callers need the difference, since only the second
  leaves a var of the same name free to answer. Innermost first. A fn is followed
  through, since a closure really does see the binding around it; what stops the
  search is a form that binds the name itself. Given ns-info, also read the initializers
  of Reagent's resolved `with-let`, whose bindings persist across renders. Reader
  conditionals in bindings use ns-info's platform, defaulting to ClojureScript."
  ([loc symbol-name]
   (lexically-bound-value loc symbol-name nil))
  ([loc symbol-name ns-info]
   (loop [child loc
          parent (z/up loc)]
     (when (some? parent)
       (let [found (when (= :list (z/tag parent))
                     (binder-lookup parent child loc symbol-name ns-info))]
         (if (some? found)
           found
           (recur parent (z/up parent))))))))

(defn- binding-name-locs [pattern]
  (let [pattern (unwrap-meta pattern)
        children (parser/written-child-locs pattern)]
    (case (some-> pattern z/tag)
      :token (when (unqualified-symbol-name pattern) [pattern])
      :vector (mapcat binding-name-locs children)
      :map (mapcat (fn [[key value]]
                     (let [kw (when (parser/kw-node? key) (z/sexpr key))]
                       (cond
                         (= :or kw) nil
                         (= :as kw) (binding-name-locs value)
                         (and kw (contains? #{"keys" "syms" "strs"} (name kw)))
                         (map unwrap-meta (parser/written-child-locs value))
                         :else (binding-name-locs key))))
                   (partition 2 children))
      nil)))

(defn binding-declaration?
  "True when loc declares a local name rather than referring to a var or a value."
  [loc]
  (boolean
   (some (fn [form]
           (when (= :list (z/tag form))
             (let [[head binding-site & args] (parser/written-child-locs form)
                   head-name (some-> head parser/sym-name)
                   patterns (cond
                              (contains? (into map-binding-heads opaque-pair-binding-heads) head-name)
                              (map first (binding-pairs binding-site nil))
                              (contains? #{"for" "doseq" "with-redefs"} head-name)
                              (mapcat (fn [[bound value]]
                                        (if (= ":let" (parser/raw bound))
                                          (map first (binding-pairs value nil))
                                          [bound]))
                                      (binding-pairs binding-site nil))
                              (= "are" head-name) [binding-site]
                              (= "letfn" head-name)
                              (map #(first (parser/written-child-locs %)) (parser/written-child-locs binding-site))
                              (and (not (contains? #{"def" "defonce"} head-name))
                                   (or (fn-like-head? head-name) (method-form? form)))
                              (filter #(parameter-list? % nil) (parameter-vectors form nil))
                              (contains? symbol-binding-heads head-name)
                              [(nth (cons binding-site args) (get symbol-binding-heads head-name) nil)])]
               (some #(same-node? loc %) (mapcat binding-name-locs patterns)))))
         (take-while some? (iterate z/up (z/up loc))))))

(defn locally-bound?
  "True when the unqualified name is in scope at loc on an active platform."
  ([loc unqualified-name] (locally-bound? loc unqualified-name nil))
  ([loc unqualified-name ns-info]
   (if (:platform-ns-info ns-info)
     (boolean (some #(locally-bound? loc unqualified-name %) (parser/ns-infos-at loc ns-info)))
     (some? (lexically-bound-value loc unqualified-name ns-info)))))

(defn bound-below?
  "True when a binding below ancestor reaches loc, with ancestor itself left out."
  [loc ancestor unqualified-name]
  (loop [child loc parent (z/up loc)]
    (if (and parent (not (same-node? parent ancestor)))
      (if (and (= :list (z/tag parent))
               (some? (binder-lookup parent child loc unqualified-name nil)))
        true
        (recur parent (z/up parent)))
      false)))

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
