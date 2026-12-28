(ns cljs-patrol.parser
  "Shared AST utilities and generic walker for ClojureScript static analysis."
  (:require
   [cljs-patrol.fs :as fs]
   [cljs-patrol.group :as group]
   [cljs-patrol.timings :as timings]
   [clojure.string :as str]
   [rewrite-clj.node :as n]
   [rewrite-clj.zip :as z])
  (:import
   (java.io
    IOException
    StringWriter
    Writer)
   (java.nio.file
    Path)
   (java.util
    HashMap
    IdentityHashMap
    Map)
   (java.util.concurrent
    Callable
    ExecutionException
    ExecutorService
    Executors
    Future
    ThreadFactory)))

(defn distinct-by [key-fn coll]
  (->> coll
       (map (juxt key-fn identity))
       (into {})
       vals))

(defn raw
  "Return the raw source string of a node, preserving :: prefixes and aliases."
  [zloc]
  (n/string (z/node zloc)))

(defn normalize-form
  "Collapse a form's source to one line, so reformatting it does not change the text.

  Both a finding's `:form` and the baseline identity built from it go through this, and
  they have to agree character for character or a baseline stops matching what produced
  it. Whitespace inside collapses to one space, and the space a line break leaves against
  a bracket goes entirely, so a form wrapped across lines with its closing bracket on one
  of its own reads the same as the one-line form it was before someone reformatted it."
  [source]
  (-> (str source)
      str/trim
      (str/replace #"\s+" " ")
      (str/replace #"([(\[{]) " "$1")
      (str/replace #" ([)\]}])" "$1")))

(def ^:private snippet-max-length 120)

(defn source-snippet
  "Return loc's source on one line, cut to 120 characters with an ellipsis, for a finding's `:form`."
  [loc]
  (let [collapsed (str/replace (try (z/string loc) (catch Exception _ "")) #"\s+" " ")]
    (if (> (count collapsed) snippet-max-length)
      (str (subs collapsed 0 (- snippet-max-length 3)) "...")
      collapsed)))

(defn kw-node?
  "True if the node is a keyword token (including :: prefixed ones)."
  [zloc]
  (and zloc
       (= :token (z/tag zloc))
       (str/starts-with? (raw zloc) ":")))

(defn sym-name
  "Return the name string of a symbol token, or nil."
  [zloc]
  (when (and zloc (= :token (z/tag zloc)))
    (let [sexpr-value (try (z/sexpr zloc) (catch Exception _ nil))]
      (when (symbol? sexpr-value) (name sexpr-value)))))

(def ^:private unevaluated-tags #{:quote :syntax-quote :unquote :unquote-splicing :uneval})

(defn unevaluated?
  "True when loc is quoted, discarded, or inside `(quote …)` or `(comment …)`."
  [loc]
  (loop [current (z/up loc)]
    (cond
      (nil? current) false
      (contains? unevaluated-tags (z/tag current)) true
      (and (= :list (z/tag current))
           (contains? #{"quote" "comment"} (some-> current z/down sym-name))) true
      :else (recur (z/up current)))))

(defn declared-name-loc
  "Return the zloc of the symbol a `def`-like form names, or nil.

  Metadata stacks — `(defclass ^:private ^:const x …)` nests one `:meta` node inside another —
  so the name is whatever is left once every layer is peeled off. Reading the slot after the
  operator directly finds a `:meta` node instead, and skips the whole form."
  [list-loc]
  (loop [loc (some-> list-loc z/down z/right)]
    (if (= :meta (some-> loc z/tag))
      (recur (some-> loc z/down z/rightmost))
      loc)))

(def ^:private deftest-heads
  "Forms that define a test var.

  `deftest-` is clojure.test's private variant. A project's own wrapper macro is named here only
  when it is spelled the same way — nothing resolves a macro across namespaces."
  #{"deftest" "deftest-"})

(defn test-name-loc
  "Return the zloc of the name a test form at `loc` defines, or nil when `loc` is no test form."
  [loc]
  (when (and (= :list (some-> loc z/tag)) (contains? deftest-heads (some-> loc z/down sym-name)))
    (declared-name-loc loc)))

(defn top-level-loc
  "Return the top-level form holding loc, or loc itself when it is one."
  [loc]
  (->> (iterate z/up loc)
       (take-while #(and % (not= :forms (z/tag %))))
       last))

(defn top-level-name
  "Return what the top-level form holding loc defines, or nil.

  The var a `def`-like form names, or the keyword a registration such as
  `(reg-event-fx ::saved …)` is keyed by."
  [loc]
  (let [top (top-level-loc loc)
        head (some-> top z/down sym-name)]
    (when (and head (= :list (z/tag top)))
      (if (str/starts-with? head "def")
        (some-> (declared-name-loc top) sym-name)
        (let [id (some-> top z/down z/right)]
          (when (kw-node? id) (raw id)))))))

(defn child-locs
  "Return the locs of loc's children, in order, or nil when it has none."
  [loc]
  (when-let [first-child (some-> loc z/down)]
    (take-while some? (iterate #(some-> % z/right) first-child))))

(defn written-child-locs
  "Return the locs of loc's children, in order, the `#_` forms dropped."
  [loc]
  (->> loc
       child-locs
       (remove #(= :uneval (z/tag %)))))

(defn reader-conditional-kind
  "Return the marker of a written reader conditional, or nil."
  [loc]
  (when (= :reader-macro (z/tag loc))
    (let [marker (some-> loc z/down raw)]
      (when (contains? #{"?" "?@"} marker) marker))))

(defn reader-conditional-branches
  "Return a reader conditional's pairs of feature loc and branch loc in source order."
  [loc]
  (when (reader-conditional-kind loc)
    (partition 2 (written-child-locs (some-> loc z/down z/right)))))

(defn reader-conditional-branch
  "Return the first branch matching the active feature names or :default."
  [loc features]
  (some (fn [[key branch]]
          (let [name (raw key)]
            (when (or (contains? features name) (= name ":default")) branch)))
        (reader-conditional-branches loc)))

(defn branch-reader
  "Return the reader conditional whose branch loc is, or nil."
  [loc]
  (let [reader (some-> loc z/up z/up)]
    (when (some #(= loc (second %)) (reader-conditional-branches reader))
      reader)))

(defn active-branch?
  "True when every reader conditional around loc picks the branch that holds it for the features."
  [features loc]
  (loop [current loc]
    (if-let [parent (z/up current)]
      (if-let [reader (branch-reader current)]
        (and (= current (reader-conditional-branch reader features)) (recur reader))
        (recur parent))
      true)))

(defn cljs-child-locs
  "Read the written children in the ClojureScript reader branch, expanding splices."
  [loc]
  (->> loc
       written-child-locs
       (mapcat (fn [form]
                 (case (reader-conditional-kind form)
                   "?@" (cljs-child-locs (reader-conditional-branch form #{":cljs"}))
                   "?" (when-let [branch (reader-conditional-branch form #{":cljs"})] [branch])
                   [form])))))

(defn- source-children [node]
  (remove #(or (n/whitespace-or-comment? %) (= :uneval (n/tag %))) (n/children node)))

(defn- unmeta-node [node]
  (if (= :meta (some-> node n/tag))
    (recur (last (source-children node)))
    node))

(defn- splice-children [node]
  (if (= :meta (n/tag node))
    (recur (last (source-children node)))
    (n/children node)))

(def ^:private collection-tags
  "The node tags that hold any number of forms.

  Any other inner node, such as a quote, a deref or metadata, holds a fixed number, and goes
  away when a conditional among them does."
  #{:forms :list :vector :map :set :fn})

(defn- conditional-nodes [root]
  (let [nodes (IdentityHashMap.)]
    (letfn [(visit [node]
              (when (and (n/inner? node) (not= :uneval (n/tag node)))
                (let [children? (reduce (fn [found child] (or (visit child) found)) false (n/children node))
                      conditional? (and (= :reader-macro (n/tag node))
                                        (contains? #{"?" "?@"} (some-> node source-children first n/string)))]
                  (when (or children? conditional?)
                    (.put nodes node (HashMap.))
                    true))))]
      (visit root))
    nodes))

(defn- platform-nodes [platform ^IdentityHashMap conditionals node]
  (if-let [^Map cache (.get conditionals node)]
    (or (.get cache platform)
        (let [projected (or (try
                              (let [marker (when (= :reader-macro (n/tag node)) (some-> node source-children first n/string))]
                                (if (contains? #{"?" "?@"} marker)
                                  (let [branches (->> node source-children second source-children (partition 2))
                                        branch (or (some (fn [[feature branch]] (when (= platform (n/string feature)) branch)) branches)
                                                   (some (fn [[feature branch]] (when (= ":default" (n/string feature)) branch)) branches))
                                        projected (when branch (platform-nodes platform conditionals branch))]
                                    (mapv #(vary-meta % assoc ::inside-reader-conditional true)
                                          (if (= "?@" marker) (into [] (mapcat splice-children) projected) projected)))
                                  (let [children (n/children node)
                                        projected (into [] (mapcat #(platform-nodes platform conditionals %)) children)]
                                    (if (or (contains? collection-tags (n/tag node))
                                            (= (->> children
                                                    (remove n/whitespace-or-comment?)
                                                    count)
                                               (->> projected
                                                    (remove n/whitespace-or-comment?)
                                                    count)))
                                      [(vary-meta (n/replace-children node projected) assoc ::contains-reader-conditional true)]
                                      []))))
                              (catch Exception _
                                ;; Keep the written form without trusting imports from its partial projection.
                                [(vary-meta node assoc ::unreadable true)])) [])]
          (.put cache platform projected)
          projected))
    [node]))

(defn cljs-view
  "Project a file zipper to its ClojureScript forms without reparsing or changing node positions.

  The :cljs branch wins over :default. A conditional with neither branch disappears,
  and a splicing conditional contributes the selected collection's children. A `#_` form
  stays as written, and a quote, deref or metadata whose form disappears goes with it."
  ([loc] (cljs-view loc (conditional-nodes (z/root loc))))
  ([loc conditionals]
   (z/of-node (first (platform-nodes ":cljs" conditionals (z/root loc)))))) ; mutate: skip first: the :forms root always projects to one node

(defn clj-view
  "Project a file zipper to its Clojure forms, preserving node positions as [[cljs-view]] does."
  [loc]
  (z/of-node (first (platform-nodes ":clj" (conditional-nodes (z/root loc)) (z/root loc))))) ; mutate: skip first: the :forms root always projects to one node

(defn inside-reader-conditional?
  "True when loc was written inside a reader conditional, including before platform projection."
  [loc]
  (some #(or (::inside-reader-conditional (meta (z/node %)))
             (reader-conditional-kind %))
        (take-while some? (iterate z/up loc))))

(defn right-siblings
  "Return the locs to the right of loc, loc itself excluded."
  [loc]
  (->> (iterate #(some-> % z/right) loc)
       rest
       (take-while some?)))

(defn position
  "Return the [row col] where zloc's node starts, or [0 1] for a node the parser gave no position.

  The parser records each node's position as metadata, so reading it costs nothing, where a
  zipper that tracks positions pays on every move. The reader-conditional marker (`?`,
  `?@`) and a namespaced map's qualifier carry none."
  [zloc]
  (let [{:keys [row col]} (meta (z/node zloc))]
    (if row [row col] [0 1])))

(defn position-span
  "Return [[row col] [end-row end-col]] of zloc's node, or nil for a node the parser gave no position."
  [zloc]
  (let [{:keys [row col end-row end-col]} (meta (z/node zloc))]
    (when row [[row col] [end-row end-col]])))

(defn position-row
  "Return the line number of zloc, or 0 for a node the parser gave no position."
  [zloc]
  (first (position zloc)))

(defn resolve-kw
  "Resolve a raw keyword string to a fully-qualified Clojure keyword.
  - ::alias/name  -> :full.ns/name  (via require alias map)
  - ::local-name  -> :current.ns/name
  - :ns/name      -> :ns/name       (unchanged)
  - :plain        -> :plain         (unchanged)
  Returns nil if the alias is unknown."
  [kw-str ns-name aliases]
  (cond
    (and (str/starts-with? kw-str "::") (str/includes? kw-str "/"))
    (let [after (subs kw-str 2)
          slash (str/index-of after "/")
          alias-part (subs after 0 slash)
          name-part (subs after (inc slash))
          full-ns (get aliases alias-part)]
      (when full-ns (keyword full-ns name-part)))

    (str/starts-with? kw-str "::")
    (keyword ns-name (subs kw-str 2))

    :else
    (keyword (subs kw-str 1))))

(defn resolve-sym
  "Resolve a raw symbol string to a fully-qualified keyword.
  - alias/name -> :full.ns/name (via require alias map)
  - name -> :current.ns/name"
  [sym-str ns-name aliases]
  (if (str/includes? sym-str "/")
    (let [slash (str/index-of sym-str "/")
          alias-part (subs sym-str 0 slash)
          name-part (subs sym-str (inc slash))
          full-ns (get aliases alias-part)]
      (when full-ns (keyword full-ns name-part)))
    (keyword ns-name sym-str)))

(defn normalize-core-symbol
  "Return a var's symbol with either core namespace read as `cljs.core`."
  [sym]
  (if (= "clojure.core" (some-> sym namespace))
    (symbol "cljs.core" (name sym))
    sym))

(defn resolve-full-symbol
  "Resolve an imported symbol, retaining its original name after a rename.

  Wildcard imports resolve only among supplied candidates: reading an ns form does not
  reveal which vars another namespace exports."
  ([head-str ns-info] (resolve-full-symbol head-str ns-info nil))
  ([head-str {:keys [aliases refers refer-names refer-alls]} candidates]
   (if-let [slash (str/index-of head-str "/")]
     (when-let [full-ns (get aliases (subs head-str 0 slash))]
       (symbol full-ns (subs head-str (inc slash))))
     (or (when-let [full-ns (get refers head-str)]
           (symbol full-ns (get refer-names head-str head-str)))
         (some (fn [{:keys [ns excludes]}]
                 (let [candidate (normalize-core-symbol (symbol ns head-str))]
                   (when (and (contains? candidates candidate)
                              (not (contains? excludes head-str)))
                     candidate)))
               refer-alls)))))

(defn extract-kw-from-vector
  "Return {:kw resolved-kw :dynamic? bool} based on the first element of vec-zloc.

  Sets :dynamic? true when the first element is not a literal keyword."
  [vec-zloc ns-name aliases]
  (when (= :vector (z/tag vec-zloc))
    (when-let [first-elem (z/down vec-zloc)]
      (if (kw-node? first-elem)
        {:kw (resolve-kw (raw first-elem) ns-name aliases)
         :dynamic? false}
        {:kw nil
         :dynamic? true}))))

(defn- invalid-ns! []
  (throw (ex-info "Malformed namespace imports" {::invalid-ns true})))

(defn- symbol-list?
  ([value] (symbol-list? value false))
  ([value allow-set?]
   (and (or (sequential? value) (and allow-set? (set? value))) (every? symbol? value))))

(defn- parse-require [libspec use?]
  (let [[lib & options] (if (vector? libspec) libspec [libspec])]
    (if (or (symbol? lib) (string? lib))
      (let [opts (into {} (map vec) (partition 2 options))
            referred (or (:refer opts) (when use? (:only opts)))
            all? (or (= :all (:refer opts)) (and use? (nil? referred)))
            _ (when-not (and (every? keyword? (keys opts))
                             (every? #(or (nil? %) (symbol? %)) [(:as opts) (:as-alias opts)])
                             (or (nil? referred) all? (symbol-list? referred))
                             (or (nil? (:exclude opts)) (symbol-list? (:exclude opts) true))
                             (or (nil? (:refer-macros opts)) (symbol-list? (:refer-macros opts)))
                             (or (nil? (:rename opts))
                                 (and (map? (:rename opts))
                                      (every? symbol? (keys (:rename opts)))
                                      (every? symbol? (vals (:rename opts))))))
                (invalid-ns!))
            excludes (->> opts :exclude (map str) set)
            renames (into {} (map (fn [[from to]] [(str from) (str to)])) (:rename opts))
            names (if all? (keys renames) (map str referred))
            imports (into {} (for [original names
                                   :when (not (contains? excludes original))]
                               [(get renames original original) original]))]
        {:full-ns (str lib)
         :as (some-> (or (:as opts) (:as-alias opts)) str)
         :imports imports
         :macro-imports (into {} (map #(vector (str %) (str %))) (:refer-macros opts))
         :refer-all? all?
         :excludes (into excludes (keys renames))})
      (invalid-ns!))))

(defn- expand-libspec
  ([node] (expand-libspec node nil))
  ([node prefix]
   (try
     (let [node (unmeta-node node)
           children (when (contains? #{:list :vector} (n/tag node)) (source-children node))
           [lib option] children
           prefix? (or (= :list (n/tag node))
                       (and option
                            (not (and (= :token (n/tag option))
                                      (or (= "nil" (n/string option))
                                          (str/starts-with? (n/string option) ":"))))))
           full-name (fn [lib] (if prefix (symbol (str prefix "." lib)) lib))]
       (if prefix?
         (let [lib (n/sexpr lib)]
           (when-not (and (symbol? lib) (next children)) (invalid-ns!))
           (->> children
                rest
                (mapcat #(expand-libspec % (full-name lib)))))
         (let [_ (when (some #(::unreadable (meta %)) (tree-seq n/inner? n/children node))
                   (invalid-ns!))
               libspec (n/sexpr node)]
           (if prefix
             (let [[lib & options] (if (vector? libspec) libspec [libspec])]
               (when-not (symbol? lib) (invalid-ns!))
               [(into [(full-name lib)] options)])
             [libspec]))))
     (catch Exception _ [::unreadable-libspec]))))

(defn- parse-ns-form
  "Read namespace imports, keeping regular and macro bindings in separate maps.

  Refers map the local name to its namespace; refer-names retain each original var name.
  Wildcards retain the namespace and excluded names without loading the imported library."
  [ns-node]
  (let [children (source-children ns-node)
        ns-name (try (n/sexpr (unmeta-node (second children))) (catch Exception _ nil))
        _ (when-not (symbol? ns-name) (invalid-ns!))
        requires-in (fn [clause-keys]
                      (for [clause (->> children
                                        rest
                                        (map unmeta-node))
                            :when (= :list (n/tag clause))
                            :let [[head & libspecs] (source-children clause)
                                  clause-key (try (n/sexpr head) (catch Exception _ nil))]
                            :when (contains? clause-keys clause-key)
                            libspec (->> libspecs
                                         (remove #(contains? #{":reload" ":reload-all" ":verbose"}
                                                             (n/string %)))
                                         (mapcat expand-libspec))
                            :let [parsed (try (parse-require libspec (contains? #{:use :use-macros} clause-key))
                                              (catch Exception _ {::invalid-import true}))]]
                        parsed))
        aliases-of (fn [requires]
                     (into {} (keep (fn [{:keys [full-ns as]}] (when as [as full-ns]))) requires))
        refers-of (fn [requires imports-key]
                    (into {} (mapcat (fn [{:keys [full-ns]
                                           :as parsed}]
                                       (for [local (keys (get parsed imports-key))] [local full-ns]))) requires))
        names-of (fn [requires imports-key] (into {} (mapcat imports-key) requires))
        alls-of (fn [requires]
                  (vec (for [{:keys [full-ns refer-all? excludes]} requires
                             :when refer-all?]
                         {:ns full-ns
                          :excludes excludes})))
        requires (requires-in #{:require :use})
        macros (requires-in #{:require-macros :use-macros})]
    {:ns-name (str ns-name)
     :shadowed-core (when (some ::invalid-import (concat requires macros)) :all)
     :aliases (aliases-of requires)
     :refers (refers-of requires :imports)
     :refer-names (names-of requires :imports)
     :refer-alls (alls-of requires)
     :macro-aliases (aliases-of macros)
     :macro-refers (merge (refers-of macros :imports) (refers-of requires :macro-imports))
     :macro-refer-names (merge (names-of macros :imports) (names-of requires :macro-imports))
     :macro-refer-alls (alls-of macros)}))

(def ^:private empty-ns-info {:ns-name "unknown"
                              :without-ns-form? true
                              :aliases {}
                              :refers {}
                              :shadowed-core :all})

(defn- shadowed-by-ns-form
  "Return the core names an ns form may shadow, or :all when it may shadow any.

  Read from the nodes rather than the parsed form, so a clause behind a reader
  conditional counts too. Every symbol the clauses write is a name they may exclude,
  rename or refer over core's, whichever clause it sits in, except the alias after an
  `:as` or `:as-alias`: `[clojure.set :as set]` names a namespace, and `set` stays core's.
  Explicit core imports leave implicit core refers in place; only their renamed local
  names may replace a different core var. Other `:use`, `:refer :all` and
  `:refer-clojure :only` clauses can take names without writing them. An `:only` in a
  `:require` libspec refers nothing, since only `:use` reads it."
  [ns-node]
  (letfn [(import-tokens [libspec use?]
            (->> libspec
                 expand-libspec
                 (mapcat (fn [spec]
                           (try
                             (let [{:keys [full-ns imports]} (parse-require spec use?)]
                               (if (contains? #{"clojure.core" "cljs.core"} full-ns)
                                 (for [[local original] imports :when (not= local original)] (symbol local))
                                 (let [tokens (filter #(or (symbol? %) (keyword? %)) (tree-seq coll? seq spec))]
                                   (if use?
                                     (conj tokens :use)
                                     (remove #{:only} tokens)))))
                             (catch Exception _
                               (cond-> (->> (tree-seq n/inner? n/children libspec)
                                            (filter #(= :token (n/tag %)))
                                            (map #(try (n/sexpr %) (catch Exception _ nil))))
                                 use? (conj :use))))))))
          (tokens-in [node]
            (let [children (when (n/inner? node) (source-children node))
                  clause (when (= :list (n/tag node))
                           (try (n/sexpr (first children)) (catch Exception _ nil)))]
              (cond
                (contains? #{:require :use :require-macros :use-macros} clause)
                (->> children
                     rest
                     (remove #(contains? #{":reload" ":reload-all" ":verbose"} (n/string %)))
                     (mapcat #(import-tokens % (contains? #{:use :use-macros} clause))))
                (= :token (n/tag node)) [(try (n/sexpr node) (catch Exception _ nil))]
                (n/inner? node) (mapcat tokens-in (n/children node)))))]
    (let [tokens (tokens-in ns-node)]
      (if (some #{:use :all :only} tokens)
        :all
        (->> (map vector (cons nil tokens) tokens)
             (remove (fn [[previous _]] (contains? #{:as :as-alias} previous)))
             (map second)
             (filter symbol?)
             (map name)
             set)))))

(def ^:private namespace-changing-heads
  "Top-level calls that switch namespace, refer names, or define vars no form names after the ns form has run."
  #{"ns" "in-ns" "require" "use" "refer" "refer-clojure" "import" "load" "intern"})

(defn- list-head-name
  "Return the name of the symbol heading list node, or nil."
  [node]
  (when (= :list (n/tag node))
    (let [head (->> (n/children node)
                    (remove n/whitespace-or-comment?)
                    first)
          value (when (= :token (some-> head n/tag)) (try (n/sexpr head) (catch Exception _ nil)))]
      (when (symbol? value) (name value)))))

(defn- written-name
  "Return the name of the symbol node writes, under any metadata, or nil."
  [node]
  (let [node (if (= :meta (some-> node n/tag)) (last (n/children node)) node)
        value (when (= :token (some-> node n/tag)) (try (n/sexpr node) (catch Exception _ nil)))]
    (when (symbol? value) (name value))))

(defn- defined-names
  "Return the vars a list node defines: a `def`-headed form's, a `declare`'s, a `defprotocol`'s methods."
  [node]
  (let [head (list-head-name node)
        arguments (->> (n/children node)
                       (remove n/whitespace-or-comment?)
                       rest)]
    (concat
     (when (= "declare" head)
       (keep written-name arguments))
     (when (= "defprotocol" head)
       (keep list-head-name arguments))
     (when (some-> head (str/starts-with? "def"))
       (keep written-name [(first arguments)])))))

(defn- shadowed-by-other-forms
  "Return the core names the top-level forms besides the ns form may shadow, or :all.

  A second ns form, an `in-ns` or a top-level `require` can bring in any name. Every var
  the file defines has its name shadowed too, at any depth: the rules settle a top-level
  `def` the same way, and read none in a `do`, a reader conditional or a function body,
  nor a `declare` or a protocol's methods, which replace core's var all the same."
  [top-level-nodes]
  (let [inner-lists (fn [node]
                      (if (or (::reader-branch (meta node)) (= :reader-macro (n/tag node)))
                        (filter #(= :list (n/tag %)) (tree-seq n/inner? n/children node))
                        [node]))
        lists (mapcat inner-lists top-level-nodes)]
    (if (some #(contains? namespace-changing-heads (list-head-name %)) lists)
      :all
      (->> (mapcat #(tree-seq n/inner? n/children %) top-level-nodes)
           (filter #(= :list (n/tag %)))
           (mapcat defined-names)
           set))))

(defn- shadowed-core
  "Return the core names a file may shadow, or :all when it may shadow any."
  [ns-node other-nodes]
  (let [by-ns (shadowed-by-ns-form ns-node)
        by-others (shadowed-by-other-forms other-nodes)]
    (if (or (= :all by-ns) (= :all by-others))
      :all
      (into by-ns by-others))))

(defn- written-shadowed-core [nodes]
  (if-let [ns-node (->> nodes
                        (filter #(= "ns" (list-head-name %)))
                        first)]
    (shadowed-core ns-node (remove #(identical? ns-node %) nodes))
    :all))

(defn- ns-info-from-nodes [nodes ^Map ns-cache]
  (when-let [ns-node (->> nodes
                          (filter #(= "ns" (list-head-name %)))
                          first)]
    (let [parsed (try (if (.containsKey ns-cache ns-node)
                        (.get ns-cache ns-node)
                        (let [parsed (parse-ns-form ns-node)]
                          (.put ns-cache ns-node parsed)
                          parsed))
                      (catch clojure.lang.ExceptionInfo e
                        (when-not (::invalid-ns (ex-data e)) (throw e))))]
      (if parsed
        (assoc parsed :shadowed-core (or (:shadowed-core parsed)
                                         (shadowed-core ns-node (remove #(identical? ns-node %) nodes))))
        empty-ns-info))))

(defn- ns-platform-nodes [platform conditionals nodes]
  (mapcat (fn [node]
            (let [projected (platform-nodes platform conditionals node)]
              (if (= :reader-macro (n/tag node))
                (map #(vary-meta % assoc ::reader-branch true) projected)
                projected)))
          nodes))

(defn find-ns-info
  "Read namespace imports separately for each platform when the written file has conditionals.

  The outer maps describe ClojureScript for callers reading a projected view. Written-source
  head resolution uses platform-ns-info and the reader branches enclosing the call."
  ([zloc] (find-ns-info zloc (conditional-nodes (z/root zloc))))
  ([zloc conditionals] (find-ns-info zloc conditionals (IdentityHashMap.)))
  ([zloc ^IdentityHashMap conditionals ns-cache]
   (let [nodes (->> (iterate z/right zloc)
                    (take-while some?)
                    (map z/node))]
     (if (some #(and (= :reader-macro (n/tag %))
                     (contains? #{"?" "?@"} (some-> % source-children first n/string)))
               (when-not (.isEmpty conditionals) (mapcat #(tree-seq n/inner? n/children %) nodes)))
       (let [cljs (ns-info-from-nodes (ns-platform-nodes ":cljs" conditionals nodes) ns-cache)
             clj (ns-info-from-nodes (ns-platform-nodes ":clj" conditionals nodes) ns-cache)]
         (when (or cljs clj)
           (assoc (or cljs clj)
                  :written-shadowed-core (written-shadowed-core nodes)
                  :platform-ns-info {:cljs cljs
                                     :clj clj})))
       (ns-info-from-nodes nodes ns-cache)))))

(defn cljs-ns-info
  "Read imports in the projected ClojureScript view of a written file."
  [first-form]
  (find-ns-info (cljs-view first-form)))

(defn- platform-active? [platform loc]
  (loop [current loc]
    (if-let [parent (z/up current)]
      (if-let [reader (branch-reader current)]
        (let [branches (reader-conditional-branches reader)
              selected (or (some (fn [[feature branch]] (when (= platform (raw feature)) branch)) branches)
                           (some (fn [[feature branch]] (when (= ":default" (raw feature)) branch)) branches))]
          (and (= current selected) (recur reader)))
        (recur parent))
      true)))

(defn ns-infos-at
  "Return imports for loc's active platforms, or both tracked contexts for an untracked branch.

  A caller must require agreement before using a shared or untracked head for a rewrite."
  [loc ns-info]
  (if-let [platforms (:platform-ns-info ns-info)]
    (let [active (filter #(platform-active? (str ":" (name %)) loc) [:cljs :clj])]
      (if (seq active)
        (map #(or (get platforms %) empty-ns-info) active)
        (map #(update (or (get platforms %) empty-ns-info) :shadowed-core
                      (fn [existing]
                        (let [written (:written-shadowed-core ns-info)]
                          (if (or (= :all existing) (= :all written))
                            :all
                            (into (set existing) written)))))
             [:cljs :clj])))
    [ns-info]))

(defn with-ns-infos
  "Return f's result for loc when every applicable namespace context agrees, or nil."
  [loc ns-info f]
  (let [results (map f (ns-infos-at loc ns-info))]
    (when (and (seq results) (apply = results))
      (first results))))

(defn macro-imports
  "Return macro bindings in the shape used by [[resolve-full-symbol]]."
  [ns-info]
  {:aliases (:macro-aliases ns-info)
   :refers (:macro-refers ns-info)
   :refer-names (:macro-refer-names ns-info)
   :refer-alls (:macro-refer-alls ns-info)})

(defn resolve-import-at
  "Return an imported token's original symbol when loc's namespace contexts agree.

  With macro? true, read only macro imports. Otherwise read regular imports; keywords
  and value references must not resolve through a macro alias sharing the same name."
  ([loc ns-info] (resolve-import-at loc ns-info false))
  ([loc ns-info macro?]
   (with-ns-infos loc ns-info
     #(resolve-full-symbol (raw loc) (if macro? (macro-imports %) %)))))

(defn resolve-kw-at
  "Resolve a keyword token through regular aliases when loc's namespace contexts agree."
  [loc ns-info]
  (with-ns-infos loc ns-info
    (fn [{:keys [ns-name aliases]}]
      (resolve-kw (raw loc) ns-name aliases))))

(defn extract-kw-at
  "Read a keyword vector with loc's imports; a non-keyword first element is dynamic."
  [loc ns-info]
  (when (= :vector (z/tag loc))
    (when-let [first-elem (z/down loc)]
      (if (kw-node? first-elem)
        {:kw (resolve-kw-at first-elem ns-info)
         :dynamic? false}
        {:kw nil
         :dynamic? true}))))

(def ^:private empty-result {:decls []
                             :usages []
                             :dynamics []})

(defn- merge-result [acc node-result]
  (if node-result
    {:decls (into (:decls acc) (:decls node-result))
     :usages (into (:usages acc) (:usages node-result))
     :dynamics (into (:dynamics acc) (:dynamics node-result))}
    acc))

(defn- collect-handlers
  "Collect unique handler functions from all enabled groups, keyed by handler type.

  With `wrap`, each handler is replaced by what `(wrap index handler)` returns, index being
  the position in `enabled-groups` of the first group naming the handler."
  ([enabled-groups] (collect-handlers enabled-groups (fn [_ handler] handler)))
  ([enabled-groups wrap]
   (let [all-handlers (->> enabled-groups
                           (map group/parse-handlers)
                           (map-indexed vector))
         gather (fn [k]
                  (->> all-handlers
                       (mapcat (fn [[index handlers]]
                                 (let [v (get handlers k)]
                                   (map #(vector index %)
                                        (cond
                                          (nil? v) nil
                                          (sequential? v) v
                                          :else [v])))))
                       (filter second)
                       (reduce (fn [[seen wrapped] [index handler]]
                                 (if (contains? seen handler)
                                   [seen wrapped]
                                   [(conj seen handler) (conj wrapped (wrap index handler))]))
                               [#{} []])
                       second))]
     {:handle-file (gather :handle-file)
      :handle-list (gather :handle-list)
      :handle-vector (gather :handle-vector)
      :handle-token (gather :handle-token)})))

(defn- call-handlers [handlers tag loc ns-info file]
  (let [fns (cond
              (#{:list :fn} tag) (:handle-list handlers)
              (= :vector tag) (:handle-vector handlers)
              (= :token tag) (:handle-token handlers))]
    (reduce (fn [acc handler]
              (merge-result acc (handler loc ns-info file)))
            empty-result
            fns)))

(defn- file-extension [^String path]
  (let [dot (.lastIndexOf path ".")]
    (when (pos? dot) (subs path dot))))

(defn- groups-for-extension [enabled-groups ext]
  (filter #(contains? (group/file-extensions %) ext) enabled-groups))

(def ^:dynamic *file-memo*
  "A map [[analyze-file]] binds afresh for each file, or nil outside one.

  A helper that answers the same question about a file's nodes over and over keeps its
  answers here under its own key, and they go when the walk is done. Each platform view
  gets its own map, so answers from the written source do not leak into the projected tree."
  nil)

(defn file-state
  "Find the atom the file being analyzed keeps under `k`, starting it at `initial` on first use.

  Outside a file, each call gets an atom of its own, so nothing is shared between calls."
  [k initial]
  (if-let [^Map memo *file-memo*]
    (or (.get memo k)
        (let [state (atom initial)]
          (.put memo k state)
          state))
    (atom initial)))

(defn enclosing-test-loc
  "Return the test form whose body holds `loc`, or nil.

  The nearest enclosing test form counts, also inside metadata, a reader conditional or any
  other form, and a helper written next to a test stays outside it. While a file is read, every
  form the walk passes keeps the node of its test, so the next token under it skips the test checks
  on the way up to that node; from a sub-zipper, which does not hold the test, that walk ends at
  its root and finds none."
  [loc]
  (let [^IdentityHashMap memo @(file-state ::enclosing-test (IdentityHashMap.))
        ancestor-of (fn [from test-node]
                      (some #(when (identical? test-node (z/node %)) %) (take-while some? (iterate z/up from))))]
    (loop [current (some-> loc z/up)
           previous nil
           passed []]
      (let [node (some-> current z/node)]
        (cond
          (nil? current)
          (do (when (= :forms (some-> previous z/tag))
                (doseq [n passed] (.put memo n nil)))
              nil)

          (.containsKey memo node)
          (let [test-node (.get memo node)]
            (doseq [n passed] (.put memo n test-node))
            (some->> test-node (ancestor-of current)))

          (test-name-loc current)
          (do (doseq [n (conj passed node)] (.put memo n node))
              current)

          :else
          (recur (z/up current) current (conj passed node)))))))

(defn- parsed-file
  "Give the ns info, reader conditionals and zipper of a file whose `source` was read into `zloc`."
  [source zloc]
  (let [conditionals (if (str/includes? source "#?") (conditional-nodes (z/root zloc)) (IdentityHashMap.))
        ns-cache (IdentityHashMap.)]
    {:ns-info (or (find-ns-info zloc conditionals ns-cache) empty-ns-info)
     :conditionals conditionals
     :ns-cache ns-cache
     :zloc zloc}))

(defn- parse-file
  "Read file and its ns form, or give {:unreadable reason} for a file the reader cannot parse."
  [file]
  (let [read (try (let [source (fs/read-text file)] [source (z/of-string source)])
                  (catch IOException e
                    {:unreadable (fs/failure-reason e)})
                  (catch Exception e
                    {:unreadable (str (.getMessage e))}))]
    (if (map? read)
      read
      (apply parsed-file read))))

(defn- walk-file [{:keys [zloc ns-info]} file-path handlers]
  (binding [*file-memo* (HashMap.)]
    (loop [loc zloc
           result (->> handlers
                       :handle-file
                       (reduce (fn [acc handler] (merge-result acc (handler zloc ns-info file-path))) empty-result))]
      (if (z/end? loc)
        {:declarations (:decls result)
         :usages (:usages result)
         :dynamic-sites (:dynamics result)}
        (let [tag (z/tag loc)]
          (recur (z/next loc)
                 (merge-result result (call-handlers handlers tag loc ns-info file-path))))))))

(defn- cljs-parsed
  "Return the ClojureScript view of `parsed` with its ns info.

  When the view cannot be built, warn and return `parsed`, so one odd file does not stop the run."
  [parsed file-path]
  (if (.isEmpty ^IdentityHashMap (:conditionals parsed))
    parsed
    (try
      (let [loc (cljs-view (:zloc parsed) (:conditionals parsed))]
        {:zloc loc
         :ns-info (or (find-ns-info loc (conditional-nodes (z/root loc)) (:ns-cache parsed)) empty-ns-info)})
      (catch Throwable e
        (binding [*out* *err*]
          (println "WARN: could not read the ClojureScript branches of" file-path ":" (str e)
                   "- reading the written source instead"))
        parsed))))

(defn- file-views [parsed file-path applicable ext]
  (if (= ".cljc" ext)
    (let [{cljs-groups true
           source-groups false} (group-by #(= #{:cljs} (group/platforms %)) applicable)]
      (cond-> []
        (seq source-groups) (conj [parsed source-groups])
        (seq cljs-groups) (conj [(cljs-parsed parsed file-path) cljs-groups])))
    [[parsed applicable]]))

(defn- walk-file-timed
  "Walk each view as [[walk-file]] does, recording both walks as one file with `parse-nanos`."
  [views file-path recorder parse-nanos]
  (let [walks (mapv (fn [[parsed applicable]]
                      (let [started (timings/now recorder)
                            nanos (long-array (count applicable))
                            handlers (collect-handlers applicable #(timings/timed-handler recorder nanos %1 %2))
                            result (walk-file parsed file-path handlers)]
                        {:result result
                         :handlers (zipmap (map group/group-id applicable) nanos)
                         :walk (- (timings/now recorder) started)}))
                    views)]
    (timings/record-file! recorder {:file file-path
                                    :handlers (apply merge (map :handlers walks))
                                    :parse parse-nanos
                                    :walk (->> walks
                                               (map :walk)
                                               (reduce +))})
    (apply merge-with into (map :result walks))))

(defn analyze-file
  "Parse the source file at the `Path` `file` and return {:declarations :usages :dynamic-sites}.
  A file the reader cannot parse gives {:unreadable reason} instead.
  Only groups whose `file-extensions` include this file's extension are invoked. With a
  `recorder`, the time each step and each group's handlers took is added to it."
  ([file enabled-groups] (analyze-file file enabled-groups nil))
  ([^Path file enabled-groups recorder]
   (let [file-path (str file)
         ext (file-extension file-path)
         applicable (groups-for-extension enabled-groups ext)]
     (when (seq applicable)
       (if recorder
         (let [started (timings/now recorder)
               parsed (parse-file file)
               views (when-not (:unreadable parsed)
                       (file-views parsed file-path applicable ext))
               parse-nanos (- (timings/now recorder) started)]
           (if views
             (walk-file-timed views file-path recorder parse-nanos)
             (do
               (timings/record-file! recorder {:file file-path
                                               :handlers {}
                                               :parse parse-nanos
                                               :walk 0})
               parsed)))
         (let [parsed (parse-file file)]
           (if (:unreadable parsed)
             parsed
             (->> (file-views parsed file-path applicable ext)
                  (map (fn [[view groups]] (walk-file view file-path (collect-handlers groups))))
                  (apply merge-with into)))))))))

(defn enabled-extensions
  "Union of the extensions `enabled-groups` declare, so a file is opened only when some enabled group can read it."
  [enabled-groups]
  (into #{} (mapcat group/file-extensions) enabled-groups))

(def ^:private worker-stack-bytes
  "Stack each worker thread gets: the 8 MiB a native binary's main thread runs on.

  A deeply nested form recurses as deep on a worker as on the main thread, where a thread
  started with the default size gets less, down to 512 KiB in a native binary on macOS."
  (* 8 1024 1024))

(def ^:private worker-factory
  (reify ThreadFactory
    (newThread [_ runnable]
      (doto (Thread. nil runnable "cljs-patrol-worker" (long worker-stack-bytes))
        (.setDaemon true)))))

(defn- analyze-file-holding-errors
  "Analyze file as [[analyze-file]] does, keeping what it writes to `*err*` instead of printing it."
  [file enabled-groups recorder]
  (let [errors (StringWriter.)
        result (binding [*err* errors]
                 (analyze-file file enabled-groups recorder))]
    {:errors (str errors)
     :result (when result (assoc result :file (str file)))}))

(defn- await-task
  "Wait for task, throwing what the task threw rather than the ExecutionException around it."
  [^Future task]
  (try
    (.get task)
    (catch ExecutionException e
      (throw (or (.getCause e) e)))))

(defn- await-printing-errors
  "Wait for `task`, write the warnings it captured to `*err*`, and give back its result."
  [task]
  (let [{:keys [errors result]} (await-task task)]
    (when (seq errors)
      (.write ^Writer *err* ^String errors)
      (.flush ^Writer *err*))
    result))

(defn- analyze-files
  "Analyze `files` on up to `jobs` worker threads, one task per file, into the non-nil results in file order.

  What a file writes to `*err*` is printed in file order too, once the files before it are done."
  [files enabled-groups recorder jobs]
  (let [thread-count (max 1 (min jobs (count files)))
        ^ExecutorService pool (Executors/newFixedThreadPool (int thread-count) worker-factory)]
    (try
      (->> files
           (mapv #(.submit pool ^Callable (fn [] (analyze-file-holding-errors % enabled-groups recorder))))
           (keep await-printing-errors)
           vec)
      (finally
        (.shutdownNow pool)))))

(defn analyze-project
  "Analyze all source files under the source folder `source` using enabled-groups.

  `source` is {:path the `Path` to read, :text the folder as typed}, and the progress line prints that text.
  Returns {:declarations :usages :dynamic-sites} across all files, `:file-results`,
  the parsed evidence with its source `:file`, including records that carry no file themselves, and
  `:unreadable-files`, each {:file :unreadable reason} the reader could not parse. With a `recorder`, the
  time discovery and each file took is added to it. Up to `jobs` files are read at once,
  one by default."
  ([source enabled-groups] (analyze-project source enabled-groups nil))
  ([source enabled-groups recorder] (analyze-project source enabled-groups recorder 1)) ; mutate: skip 1: worker pool clamps both zero and one to one worker
  ([{:keys [path text]} enabled-groups recorder jobs]
   (let [discover #(fs/source-paths path (enabled-extensions enabled-groups))
         files (if recorder (timings/timed recorder :discovery discover) (discover))]
     (binding [*out* *err*]
       (println (str "Analyzing " (count files) " files under " text " ...")))
     (let [results (analyze-files files enabled-groups recorder jobs)]
       {:declarations (mapcat :declarations results)
        :usages (mapcat :usages results)
        :dynamic-sites (mapcat :dynamic-sites results)
        :file-results results
        :unreadable-files (->> results
                               (filter :unreadable)
                               (mapv #(select-keys % [:file :unreadable])))}))))

(defn descendant-locs
  "Return the locs strictly inside `loc`, confined to it."
  [loc]
  (let [inside? (fn [candidate]
                  (loop [current candidate]
                    (cond
                      (nil? current) false
                      (identical? (z/node current) (z/node loc)) true
                      :else (recur (z/up current)))))]
    (->> (iterate #(some-> % z/next) loc)
         rest
         (take-while #(and % (not (z/end? %)) (inside? %))))))

(defn enclosing-definition-name
  "Return the name of the nearest enclosing `def`-like form, or nil.

  A deref's own text is often just a var name, so two reads of one var in a file would be
  a single baseline identity. What the read sits in — a test, a fixture, a helper — tells
  them apart and moves with the code, where a row does not."
  [loc]
  (loop [current (z/up loc)]
    (cond
      (nil? current) nil
      (and (= :list (z/tag current))
           (some-> current z/down sym-name (str/starts-with? "def")))
      (some-> (declared-name-loc current) sym-name)
      :else (recur (z/up current)))))
