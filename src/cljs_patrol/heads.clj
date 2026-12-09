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
   (java.util Collections IdentityHashMap)))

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
    "binding" "with-redefs" "with-open" "with-let" "with-local-vars" "doseq" "for" "dotimes"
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
                 (when (and (symbol? value) (nil? (namespace value)) (not= '& value)) [(name value)]))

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

(defn- arity-list-node? [node]
  (and (contains? #{:list :fn} (n/tag node))
       (= :vector (some-> (first (code-forms node)) unwrap-meta-node n/tag))))

(defn- arity-nodes
  "Return the arities among `forms`, the forms after a fn-like form's head.

  A single arity is its parameter vector: the first vector, after a name, a docstring,
  an attr map or a Rum mixin such as `(rum/local 0 ::n)`. A multi-arity form gives a list
  per arity, whose first child is that arity's parameters. A vector in a body, the return
  of a Hiccup view, is never a parameter list, since the parameters come before the body."
  [forms]
  (loop [remaining (seq forms)]
    (let [form (first remaining)]
      (cond
        (nil? remaining) []
        (= :vector (n/tag (unwrap-meta-node form))) [form]
        (arity-list-node? form) (filter arity-list-node? remaining)
        :else (recur (next remaining))))))

(defn arities
  "Return `{:params … :body […]}` for each arity of a function form, from `start`, the loc after its head.
  The arities are those [[arity-nodes]] finds; the body holds the forms after the parameters, in order."
  [start]
  (let [locs (take-while some? (iterate z/right start))]
    (for [opening (arity-nodes (map z/node locs))
          :let [loc (first (filter #(identical? opening (z/node %)) locs))
                params (if (contains? #{:list :fn} (n/tag opening)) (z/down loc) loc)]]
      {:params (unwrap-meta params)
       :body (parser/right-siblings params)})))

(defn- platform-children [platform ^IdentityHashMap branches ^IdentityHashMap untracked node]
  (letfn [(project [child]
            (if (= :reader-macro (n/tag child))
              (let [[marker alternatives] (code-forms child)
                    kind (n/string marker)]
                (if (contains? #{"?" "?@"} kind)
                  (let [pairs (partition 2 (code-forms alternatives))
                        _ (when-not (.containsKey branches child)
                            (let [unknown (keep (fn [[feature value]]
                                                  (when-not (contains? #{:clj :cljs} (token-value feature)) value))
                                                pairs)]
                              (when (seq unknown) (.put untracked child unknown))))
                        branch (or (.get branches child)
                                   (some (fn [[feature value]]
                                           (when (contains? #{platform :default} (token-value feature)) value))
                                         pairs))]
                    (when branch
                      (if (= "?@" kind)
                        (platform-children platform branches untracked branch)
                        (project branch))))
                  [child]))
              [child]))]
    (mapcat project (when (some-> node n/inner?) (code-forms node)))))

(def ^:private method-defining-heads
  #{"reify" "deftype" "defrecord" "extend-type" "extend-protocol" "proxy" "specify" "specify!"
    "definterface" "defprotocol"})

(defn- form-parent
  "Return the parent outside metadata and reader wrappers, including splice containers."
  [loc]
  (loop [current loc]
    (when-let [parent (z/up current)]
      (cond
        (parser/branch-reader current) (recur (parser/branch-reader current))
        (= :meta (some-> parent z/tag)) (recur parent)
        (= "?@" (some-> parent parser/branch-reader parser/reader-conditional-kind))
        (recur (parser/branch-reader parent))
        :else parent))))

(defn method-definition?
  "Return true when loc defines a method or signature, including through reader conditionals."
  [loc]
  (let [parent (form-parent loc)]
    (and (contains? #{:list :fn} (z/tag loc))
         (contains? #{:list :fn} (some-> parent z/tag))
         (contains? method-defining-heads (some-> parent z/down parser/sym-name)))))

(defn- binding-scope [children binding regions]
  {:names (if binding (binding-names binding children) #{})
   :regions regions})

(defn- sequential-scopes [children elements body]
  (when-let [[binding value & later] (seq elements)]
    (let [regions (concat later body)]
      (concat
       (when value
         (if (= :let (token-value binding))
           (sequential-scopes children (children value) regions)
           [(binding-scope children binding (cons binding regions))]))
       (sequential-scopes children later body)))))

(defn- function-scopes [children arguments]
  (loop [remaining (seq arguments)]
    (when-let [opening (first remaining)]
      (let [node (unwrap-meta-node opening)]
        (cond
          ;; Defaults can call earlier parameters; keeping the whole vector errs toward a local.
          (= :vector (n/tag node)) [(binding-scope children node remaining)]
          (and (contains? #{:list :fn} (n/tag node))
               (= :vector (some-> node children first unwrap-meta-node n/tag)))
          (mapcat #(function-scopes children (children (unwrap-meta-node %)))
                  (filter #(contains? #{:list :fn} (n/tag (unwrap-meta-node %))) remaining))
          :else (recur (next remaining)))))))

(defn- hint-binding-scope
  ([children binding regions]
   (hint-binding-scope children binding regions (last regions)))
  ([children binding regions end]
   {:names (if binding (binding-names binding children) #{})
    :binding binding
    :regions regions
    :region-ranges (when-let [start (first regions)] [[start end]])}))

(defn- hint-sequential-scopes
  ([children elements body]
   (hint-sequential-scopes children elements body (or (last body) (last elements))))
  ([children elements body end]
   (letfn [(scopes [elements]
             (when-let [[binding value & later] (seq elements)]
               (let [regions (concat later body)]
                 (concat
                  (when value
                    (if (= :let (token-value binding))
                      (hint-sequential-scopes children (children value) regions end)
                      [(assoc (hint-binding-scope children binding [binding]) :possible? true)
                       (hint-binding-scope children binding regions end)]))
                  (scopes later)))))]
     (scopes elements))))

(defn- hint-function-scopes [children arguments]
  (loop [remaining (seq arguments)]
    (when-let [opening (first remaining)]
      (let [node (unwrap-meta-node opening)]
        (cond
          ;; A pattern's defaults can still refer to an outer binding of the same name.
          (= :vector (n/tag node)) [(assoc (hint-binding-scope children node [opening]) :possible? true)
                                    (hint-binding-scope children node (rest remaining))]
          (and (contains? #{:list :fn} (n/tag node))
               (= :vector (some-> node children first unwrap-meta-node n/tag)))
          (mapcat #(hint-function-scopes children (children (unwrap-meta-node %)))
                  (filter #(contains? #{:list :fn} (n/tag (unwrap-meta-node %))) remaining))
          :else (recur (next remaining)))))))

(defn- form-scopes [loc children hints?]
  (let [binding-scope (if hints? hint-binding-scope binding-scope)
        sequential-scopes (if hints? hint-sequential-scopes sequential-scopes)
        [head & arguments] (children (z/node loc))
        head-value (some-> head token-value)
        head-name (when (symbol? head-value) (name head-value))
        functions #((if hints? hint-function-scopes function-scopes) children %)
        method? (method-definition? loc)]
    (cond
      method?
      (let [scopes (functions arguments)]
        (if (contains? #{"defprotocol" "definterface"}
                       (some-> loc form-parent z/down parser/sym-name))
          (map #(assoc % :regions [] :region-ranges []) scopes)
          scopes))

      (contains? let-like-heads head-name)
      (sequential-scopes children (children (unwrap-meta-node (first arguments)))
                         (if (contains? #{"if-let" "if-some"} head-name)
                           (take 1 (rest arguments))
                           (rest arguments)))

      (= "letfn" head-name)
      (let [definitions (map unwrap-meta-node (children (unwrap-meta-node (first arguments))))]
        (cons {:names (set (mapcat #(binding-names (first (children %)) children) definitions))
               :regions (concat definitions (rest arguments))}
              (mapcat #(functions (rest (children %))) definitions)))

      (= "as->" head-name)
      ;; A surrounding macro can supply an unwritten argument; either symbol may be the name.
      (for [[binding & remaining] (take 2 (take-while seq (iterate rest arguments)))
            :when (symbol? (some-> binding unwrap-meta-node token-value))]
        (assoc (binding-scope children binding remaining) :possible? true))

      (contains? #{"deftype" "defrecord"} head-name)
      [(binding-scope children (second arguments) (drop 2 arguments))]

      (or (contains? fn-like-heads head-name)
          (and (some-> head-name (str/starts-with? "def"))
               (not (contains? #{"def" "defonce"} head-name))
               (not (contains? method-defining-heads head-name))))
      (let [scopes (functions (if (= "defmethod" head-name) (drop 2 arguments) arguments))]
        (if (and (contains? #{"fn" "fn*"} head-name)
                 (symbol? (some-> arguments first unwrap-meta-node token-value)))
          (cons (binding-scope children (first arguments)
                               (if (seq scopes) (mapcat :regions scopes) [(z/node loc)])) scopes)
          scopes))

      (= "catch" head-name)
      [(binding-scope children (second arguments) (drop 2 arguments))]

      (= "this-as" head-name)
      [(binding-scope children (first arguments) (rest arguments))]

      (= "are" head-name)
      [(binding-scope children (first arguments) (take 1 (rest arguments)))]

      (contains? #{"amap" "areduce"} head-name)
      (let [body (drop (if (= "areduce" head-name) 4 3) arguments)]
        (->> arguments rest (take 2) (map #(binding-scope children % body)))))))

(def ^:private max-unknown-reader-conditionals 3)

(def ^:private max-form-scope-alternatives 8)

(defn- binding-form?
  "True when the form at `loc` introduces local bindings, by its head or as a method definition."
  [loc]
  (let [head-value (some-> loc z/node code-forms first token-value)
        head-name (when (symbol? head-value) (name head-value))]
    (boolean
     (or (method-definition? loc)
         (contains? let-like-heads head-name)
         (contains? fn-like-heads head-name)
         (contains? #{"letfn" "as->" "deftype" "defrecord" "catch" "this-as" "are" "amap" "areduce"} head-name)
         (and (some-> head-name (str/starts-with? "def"))
              (not (contains? #{"def" "defonce"} head-name))
              (not (contains? method-defining-heads head-name)))))))

(defn- conservative-form-scopes
  "Return one scope binding every name written in the form, over the whole form.

  The fallback for a binding form with too many reader conditionals to project exactly: it
  reads no slots, so a splice or a conditional opening cannot hide a binding from it."
  [loc]
  (when (binding-form? loc)
    (let [node (z/node loc)
          names (into #{}
                      (keep #(let [value (token-value %)]
                               (when (or (symbol? value) (keyword? value)) (name value))))
                      (tree-seq n/inner? code-forms node))]
      [{:names names
        :possible? true
        :regions [node]}])))

(defn- possible-form-scopes
  ([loc platform written-branches] (possible-form-scopes loc platform written-branches false))
  ([loc platform ^IdentityHashMap written-branches hints?]
  ;; Keep exact splice slots while the number of views is small; uncertainty beyond the budget stays local.
   (let [seen (Collections/newSetFromMap (IdentityHashMap.))]
     (loop [pending [(if written-branches (IdentityHashMap. written-branches) (IdentityHashMap.))]
            results []]
       (if-let [^IdentityHashMap branches (peek pending)]
         (let [untracked (IdentityHashMap.)
               children (partial platform-children platform branches untracked)
               result (vec (form-scopes loc children hints?))
               remaining (pop pending)]
           (doseq [[reader _] untracked] (.add seen reader))
           (if (> (.size seen) max-unknown-reader-conditionals)
             (conservative-form-scopes loc)
             (if-let [[reader alternatives] (first untracked)]
               (let [choices (cons nil alternatives)]
                 (if (> (+ (count results) (count remaining) (count choices)) max-form-scope-alternatives)
                   (conservative-form-scopes loc)
                   (recur (into remaining
                                (map (fn [branch]
                                       (doto (IdentityHashMap. branches) (.put reader branch))))
                                choices)
                          results)))
               (recur remaining (conj results (if (pos? (.size branches))
                                                (map #(assoc % :possible? true) result)
                                                result))))))
         (mapcat identity results))))))

(defn- cached-form-scopes
  ([loc platform] (cached-form-scopes loc platform false))
  ([loc platform hints?]
   (let [^IdentityHashMap cache @(parser/file-state [::scopes platform hints?] (IdentityHashMap.))
         node (z/node loc)]
     (if (.containsKey cache node)
       (.get cache node)
       (let [scopes (vec (possible-form-scopes loc platform nil hints?))]
         (.put cache node scopes)
         scopes)))))

(defn form-binding-scopes
  "Return a form's binding names and node regions, separately for each platform.

  Scopes are ordered from earlier bindings to later bindings, so a later scope wins
  when regions overlap. :possible? marks scopes that cannot prove shadowing. :binding
  identifies scopes from the same declaration. :region-ranges compress each contiguous
  run of region roots to its inclusive endpoints without expanding sequential tails.
  This hint-only traversal and cache are separate from binding-scopes so discovering
  endpoints cannot consume the reader uncertainty budget used by resolve-head."
  [loc]
  (for [platform [:clj :cljs]
        scope (cached-form-scopes loc platform true)]
    (cond-> (assoc scope :form loc :platform platform :binding (or (:binding scope) (z/node loc)))
      (not (contains? scope :region-ranges))
      (assoc :region-ranges (when (seq (:regions scope))
                              [[(first (:regions scope)) (last (:regions scope))]])))))

(defn binding-scopes
  "Return enclosing forms that bind bare name at loc, with their active platforms.

  Each result holds the binding form's loc in :form and a set of :clj and :cljs in
  :platforms. Initializers and parameter vectors with their bodies are separate regions;
  reader conditionals select binding slots and destructuring names independently on each
  platform. Unknown features contribute possible bindings on both platforms. An untracked
  branch keeps its written regions and considers both platforms' bindings. Beyond three
  unknown readers or eight alternatives, all written binding-slot names cover the whole form."
  [loc unqualified-name]
  (let [path (take-while some? (iterate z/up loc))
        ancestors (IdentityHashMap.)
        active-platforms (seq (filter #(parser/active-branch? #{(str %)} loc) [:clj :cljs]))
        written-branches (when-not active-platforms (IdentityHashMap.))]
    (doseq [location path]
      (.put ancestors (z/node location) true)
      (when written-branches
        (when-let [reader (parser/branch-reader location)]
          (.put written-branches (z/node reader) (z/node location)))))
    (into []
          (keep (fn [form]
                  (when (contains? #{:list :fn} (z/tag form))
                    (let [platforms
                          (into #{}
                                (filter (fn [platform]
                                          (some (fn [{:keys [names regions]}]
                                                  (and (contains? names unqualified-name)
                                                       (some #(.containsKey ancestors %) regions)))
                                                ;; Untracked regions depend on the written branch containing loc.
                                                (if written-branches
                                                  (possible-form-scopes form platform written-branches)
                                                  (cached-form-scopes form platform)))))
                                (or active-platforms [:clj :cljs]))]
                      (when (seq platforms) {:form form
                                             :platforms platforms})))))
          (rest path))))

(defn- form-binds-name? [loc unqualified-name]
  (and (contains? #{:list :fn} (z/tag loc))
       (some (fn [platform]
               (some #(contains? (:names %) unqualified-name) (cached-form-scopes loc platform)))
             [:clj :cljs])))

(defn locally-bound?
  "Return true when any enclosing form introduces the bare name, regardless of region or platform.

  Preserve the conservative query for callers that have not migrated to binding-scopes;
  these callers also use it to exclude binding declarations from value references."
  [loc unqualified-name]
  (boolean (some #(form-binds-name? % unqualified-name)
                 (take-while some? (iterate z/up (z/up loc))))))

(defn bound-below?
  "Return true when a form below ancestor introduces the bare name, regardless of region or platform."
  [loc ancestor unqualified-name]
  (boolean (some #(form-binds-name? % unqualified-name)
                 (take-while #(and % (not (identical? (z/node %) (z/node ancestor))))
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

(defn- resolve-head-with
  "Resolve one platform, giving bare locals precedence over imports."
  [loc ns-info candidates bound?]
  (let [head (some-> loc z/down)
        head-name (parser/sym-name head)
        head-str (some-> head parser/raw)
        bare? (= head-name head-str)
        resolved (when head-name
                   (or (when (and bare? (contains? special-forms head-name))
                         (symbol "cljs.core" head-name))
                       (when (and bare? (bound? head-name)) (symbol head-name))
                       (parser/resolve-full-symbol head-str ns-info candidates)
                       (when (or (seq (:macro-aliases ns-info))
                                 (seq (:macro-refers ns-info))
                                 (seq (:macro-refer-alls ns-info)))
                         (parser/resolve-full-symbol head-str
                                                     {:aliases (:macro-aliases ns-info)
                                                      :refers (:macro-refers ns-info)
                                                      :refer-names (:macro-refer-names ns-info)
                                                      :refer-alls (:macro-refer-alls ns-info)}
                                                     candidates))
                       (when-not (or (not bare?)
                                     (interop-name? head-name)
                                     (core-name-shadowed? ns-info head-name))
                         (symbol "cljs.core" head-name))
                       (symbol head-str)))]
    (parser/normalize-core-symbol resolved)))

(defn resolve-head
  "Return the head's qualified symbol, checking locals before regular and macro imports.

  Normalize core symbols to cljs.core. Preserve bare locals and unknown names as written;
  special forms always resolve to core. Resolve shared source only when its active platforms
  agree. Without platform contexts, read the default ClojureScript view. With candidates,
  return only a member of that set. An optional bound? predicate
  adds caller-known bindings to the shared scope model."
  ([loc ns-info] (resolve-head loc ns-info nil nil))
  ([loc ns-info candidates] (resolve-head loc ns-info candidates nil))
  ([loc ns-info candidates bound?]
   (let [scopes (delay (binding-scopes loc (some-> loc z/down parser/sym-name)))
         tagged-info (if (:platform-ns-info ns-info)
                       (update ns-info :platform-ns-info
                               #(into {} (map (fn [[platform info]] [platform (when info (assoc info ::platform platform))])) %))
                       ns-info)
         resolve-in (fn [info]
                      (let [local? (fn [head]
                                     (or (and bound? (bound? head))
                                         (some #(contains? (:platforms %) (or (::platform info) :cljs)) @scopes)))]
                        (if candidates
                          (when (contains? candidates (resolve-head-with loc info candidates (constantly false)))
                            (let [resolved (resolve-head-with loc info candidates local?)]
                              (when (contains? candidates resolved) resolved)))
                          (resolve-head-with loc info nil local?))))
         resolved (map resolve-in (parser/ns-infos-at loc tagged-info))]
     (when (apply = resolved) (first resolved)))))
