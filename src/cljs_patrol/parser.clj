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
  (last (take-while #(and % (not= :forms (z/tag %))) (iterate z/up loc))))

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
  (remove #(= :uneval (z/tag %)) (child-locs loc)))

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
  (mapcat (fn [form]
            (case (reader-conditional-kind form)
              "?@" (cljs-child-locs (reader-conditional-branch form #{":cljs"}))
              "?" (when-let [branch (reader-conditional-branch form #{":cljs"})] [branch])
              [form]))
          (written-child-locs loc)))

(defn- source-children [node]
  (remove #(or (n/whitespace-or-comment? %) (= :uneval (n/tag %))) (n/children node)))

(defn- splice-children [node]
  (if (= :meta (n/tag node))
    (recur (last (source-children node)))
    (n/children node)))

(def ^:private collection-tags
  "The node tags that hold any number of forms.

  Any other inner node, such as a quote, a deref or metadata, holds a fixed number, and goes
  away when a conditional among them does."
  #{:forms :list :vector :map :set :fn})

(defn- cljs-nodes [node]
  (let [marker (when (= :reader-macro (n/tag node)) (some-> node source-children first n/string))]
    (if (contains? #{"?" "?@"} marker)
      (let [branches (->> node source-children second source-children (partition 2))
            branch (or (some (fn [[feature branch]] (when (= ":cljs" (n/string feature)) branch)) branches)
                       (some (fn [[feature branch]] (when (= ":default" (n/string feature)) branch)) branches))
            projected (when branch (cljs-nodes branch))]
        (if (= "?@" marker) (mapcat splice-children projected) projected))
      (cond
        (= :uneval (n/tag node))
        [node]

        (n/inner? node)
        (let [children (n/children node)
              projected (mapcat cljs-nodes children)]
          (if (or (contains? collection-tags (n/tag node))
                  (= (count (remove n/whitespace-or-comment? children))
                     (count (remove n/whitespace-or-comment? projected))))
            [(n/replace-children node projected)]
            []))

        :else
        [node]))))

(defn cljs-view
  "Project a file zipper to its ClojureScript forms without reparsing or changing node positions.

  The :cljs branch wins over :default. A conditional with neither branch disappears,
  and a splicing conditional contributes the selected collection's children. A `#_` form
  stays as written, and a quote, deref or metadata whose form disappears goes with it."
  [loc]
  (z/of-node (first (cljs-nodes (z/root loc))))) ; mutate: skip first: the :forms root always projects to one node

(defn right-siblings
  "Return the locs to the right of loc, loc itself excluded."
  [loc]
  (take-while some? (rest (iterate #(some-> % z/right) loc))))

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

(defn resolve-full-symbol
  "Return the fully qualified symbol `head-str` names through the ns form's aliases or refers, or nil."
  [head-str {:keys [aliases refers]}]
  (cond
    (str/includes? head-str "/")
    (let [slash (str/index-of head-str "/")
          alias-part (subs head-str 0 slash)
          name-part (subs head-str (inc slash))]
      (when-let [full-ns (get aliases alias-part)]
        (symbol full-ns name-part)))

    :else
    (when-let [full-ns (get refers head-str)]
      (symbol full-ns head-str))))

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

(defn- parse-require
  "Read one libspec: a symbol, or a vector of a namespace and its options.

  Options are read in pairs, so a trailing flag such as `:reload` is ignored. A prefix list,
  such as `(clojure [string :as str])`, gives nil, as it did before `:use` was read."
  [libspec use?]
  (let [[ns-sym & options] (cond
                             (symbol? libspec) [libspec]
                             (vector? libspec) libspec)]
    (when (or (symbol? ns-sym) (string? ns-sym))
      (let [opts (->> options
                      (partition-all 2)
                      (filter #(= 2 (count %)))
                      (map vec)
                      (into {}))
            refers (or (:only opts) (:refer opts))]
        {:full-ns (str ns-sym)
         :as (some-> (:as opts) str)
         :refers (when (sequential? refers) (map str refers))
         :macro-refers (map str (:refer-macros opts))
         :refer-all? (or (= :all refers) (and use? (nil? refers)))
         :excludes (->> opts :exclude (map str) set)}))))

(defn- parse-ns-form
  "Return the ns name, aliases and refers from require and use clauses, including macro imports.

  {:ns-name str :aliases {alias-str full-ns-str} :refers {refer-name-str full-ns-str}
   :macro-aliases {…} :macro-refers {…} :refer-alls [{:ns str :excludes #{str …}} …]}.
  Macro aliases and refers are kept apart, so a
  `:require-macros` alias never replaces the `:require` alias of the same name."
  [ns-sexpr]
  (let [requires-in (fn [clause-key]
                      (for [clause (rest ns-sexpr)
                            :when (and (seq? clause) (= clause-key (first clause)))
                            req (rest clause)
                            :let [parsed (parse-require req (= :use clause-key))]
                            :when parsed]
                        parsed))
        aliases-of (fn [requires]
                     (into {}
                           (keep (fn [{:keys [full-ns as]}]
                                   (when as [as full-ns])))
                           requires))
        refers-of (fn [requires refers-key]
                    (into {}
                          (mapcat (fn [{:keys [full-ns]
                                        :as parsed}]
                                    (map (fn [r] [r full-ns]) (get parsed refers-key))))
                          requires))
        requires (concat (requires-in :require) (requires-in :use))
        macro-requires (concat (requires-in :require-macros) (requires-in :use-macros))]
    {:ns-name (str (second ns-sexpr))
     :aliases (aliases-of requires)
     :alias-alternatives (reduce (fn [acc {:keys [as full-ns]}]
                                   (if as (update acc as (fnil conj #{}) full-ns) acc))
                                 {} requires)
     :refers (refers-of requires :refers)
     :macro-aliases (aliases-of macro-requires)
     :macro-refers (merge (refers-of macro-requires :refers)
                          (refers-of requires :macro-refers))
     :refer-alls (vec (for [{:keys [full-ns refer-all? excludes]} (concat requires macro-requires)
                            :when refer-all?]
                        {:ns full-ns
                         :excludes excludes}))}))

(def ^:private empty-ns-info {:ns-name "unknown"
                              :aliases {}
                              :refers {}
                              :shadowed-core :all})

(defn- shadowed-by-ns-form
  "Return the core names an ns form may shadow, or :all when it may shadow any.

  Read from the nodes rather than the parsed form, so a clause behind a reader
  conditional counts too. Every symbol the clauses write is a name they may exclude,
  rename or refer over core's, whichever clause it sits in, except the alias after an
  `:as` or `:as-alias`: `[clojure.set :as set]` names a namespace, and `set` stays core's.
  A `:use`, a `:refer :all` or a `:refer-clojure :only` can take a core name without
  writing it, so any one of them takes them all."
  [ns-node]
  (let [tokens (->> (tree-seq n/inner? n/children ns-node)
                    (filter #(= :token (n/tag %)))
                    (map #(try (n/sexpr %) (catch Exception _ nil))))]
    (if (some #{:use :all :only} tokens)
      :all
      (->> (map vector (cons nil tokens) tokens)
           (remove (fn [[previous _]] (contains? #{:as :as-alias} previous)))
           (map second)
           (filter symbol?)
           (map name)
           set))))

(def ^:private namespace-changing-heads
  "Top-level calls that switch namespace, refer names, or define vars no form names after the ns form has run."
  #{"ns" "in-ns" "require" "use" "refer" "refer-clojure" "load" "intern"})

(defn- list-head-name
  "Return the name of the symbol heading list node, or nil."
  [node]
  (when (= :list (n/tag node))
    (let [head (first (remove n/whitespace-or-comment? (n/children node)))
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
        arguments (rest (remove n/whitespace-or-comment? (n/children node)))]
    (concat
     (when (= "declare" head)
       (keep written-name arguments))
     (when (= "defprotocol" head)
       (keep list-head-name arguments))
     (when (some-> head (str/starts-with? "def"))
       (keep written-name [(first arguments)])))))

(defn- defined-vars [nodes]
  (let [descend? #(and (n/inner? %)
                       (not (contains? #{:uneval :quote :syntax-quote} (n/tag %)))
                       (not (contains? #{"quote" "comment"} (list-head-name %))))]
    (->> (mapcat #(tree-seq descend? n/children %) nodes)
         (filter #(= :list (n/tag %)))
         (mapcat defined-names)
         set)))

(defn- shadowed-by-other-forms
  "Return the core names the top-level forms besides the ns form may shadow, or :all.

  A second ns form, an `in-ns` or a top-level `require` can bring in any name. Every var
  the file defines has its name shadowed too, at any depth: the rules settle a top-level
  `def` the same way, and read none in a `do`, a reader conditional or a function body,
  nor a `declare` or a protocol's methods, which replace core's var all the same."
  [top-level-nodes]
  (let [inner-lists (fn [node]
                      (if (= :reader-macro (n/tag node))
                        (filter #(= :list (n/tag %)) (tree-seq n/inner? n/children node))
                        [node]))
        lists (mapcat inner-lists top-level-nodes)]
    (if (some #(contains? namespace-changing-heads (list-head-name %)) lists)
      :all
      (defined-vars top-level-nodes))))

(defn- shadowed-core
  "Return the core names a file may shadow, or :all when it may shadow any."
  [ns-node other-nodes]
  (let [by-ns (shadowed-by-ns-form ns-node)
        by-others (shadowed-by-other-forms other-nodes)]
    (if (or (= :all by-ns) (= :all by-others))
      :all
      (into by-ns by-others))))

(defn- cljs-ns-form [loc]
  (case (z/tag loc)
    :list (apply list (map cljs-ns-form (cljs-child-locs loc)))
    :vector (mapv cljs-ns-form (cljs-child-locs loc))
    (z/sexpr loc)))

(defn cljs-ns-info
  "Read the aliases and refers in the active CLJS branch of a written ns form."
  [first-form]
  (when-let [ns-loc (some #(when (and (= :list (z/tag %)) (= "ns" (sym-name (z/down %)))) %)
                          (take-while some? (iterate z/right first-form)))]
    (try (parse-ns-form (cljs-ns-form ns-loc))
         (catch Exception _ nil))))

(defn- written-ns-form
  "Read all written ns branches, keeping each alternative libspec's options together."
  [loc]
  (letfn [(combinations [children]
            (reduce (fn [prefixes child]
                      (for [prefix prefixes
                            suffix (forms child)]
                        (into prefix suffix)))
                    [[]] children))
          (forms [child]
            (case (reader-conditional-kind child)
              "?" (mapcat (comp forms second) (reader-conditional-branches child))
              "?@" (mapcat #(combinations (written-child-locs (second %)))
                           (reader-conditional-branches child))
              (case (z/tag child)
                :vector (map #(vector (vec %)) (combinations (written-child-locs child)))
                :list [[(apply list (mapcat #(mapcat identity (forms %)) (written-child-locs child)))]]
                [[(z/sexpr child)]])))]
    (-> loc forms first first))) ; mutate: skip first: forms gives one list holding only the ns form

(defn find-ns-info
  "Find and parse the ns form from a rewrite-clj zip.

  rewrite-clj positions at the first top-level form (not a :forms wrapper).
  Walk top-level siblings with z/right until the ns form is found."
  [zloc]
  ; mutate: skip and: z/right yields siblings or nil; siblings are never traversal end markers.
  (let [top-level (take-while #(and % (not (z/end? %))) (iterate z/right zloc))]
    (when-let [ns-loc (first (filter #(and (= :list (z/tag %)) (= "ns" (sym-name (z/down %)))) top-level))]
      (let [other-nodes (->> top-level
                             (remove #(identical? (z/node %) (z/node ns-loc)))
                             (map z/node))]
        (try (-> ns-loc written-ns-form parse-ns-form
                 (assoc :defined-vars (defined-vars other-nodes)
                        :shadowed-core (shadowed-core (z/node ns-loc) other-nodes)))
             (catch Exception _ empty-ns-info))))))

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
   (let [all-handlers (map-indexed vector (map group/parse-handlers enabled-groups))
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

(defn- warn-unparsed
  "Print the warning for a file that could not be read or parsed, and give nil."
  [file-path reason]
  (binding [*out* *err*]
    (println "WARN: could not parse" file-path ":" reason))
  nil)

(defn- parse-file
  "Read file and its ns form, or warn and return nil for a file the reader cannot parse."
  [file file-path]
  (when-let [zloc (try (z/of-string (fs/read-text file))
                       (catch IOException e
                         (warn-unparsed file-path (fs/failure-reason e)))
                       (catch Exception e
                         (warn-unparsed file-path (.getMessage e))))]
    {:ns-info (or (find-ns-info zloc) empty-ns-info)
     :zloc zloc}))

(defn- walk-file [{:keys [zloc ns-info]} file-path handlers]
  (binding [*file-memo* (HashMap.)]
    (loop [loc zloc
           result (reduce (fn [acc handler] (merge-result acc (handler zloc ns-info file-path)))
                          empty-result
                          (:handle-file handlers))]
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
  (try
    (let [loc (cljs-view (:zloc parsed))]
      {:zloc loc
       :ns-info (or (find-ns-info loc) empty-ns-info)})
    (catch Throwable e
      (binding [*out* *err*]
        (println "WARN: could not read the ClojureScript branches of" file-path ":" (str e)
                 "- reading the written source instead"))
      parsed)))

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
                                    :walk (reduce + (map :walk walks))})
    (apply merge-with into (map :result walks))))

(defn analyze-file
  "Parse the source file at the `Path` `file` and return {:declarations :usages :dynamic-sites}.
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
               parsed (some-> (parse-file file file-path) (file-views file-path applicable ext))
               parse-nanos (- (timings/now recorder) started)]
           (if parsed
             (walk-file-timed parsed file-path recorder parse-nanos)
             (do
               (timings/record-file! recorder {:file file-path
                                               :handlers {}
                                               :parse parse-nanos
                                               :walk 0})
               nil)))
         (some-> (parse-file file file-path)
                 (file-views file-path applicable ext)
                 (->> (map (fn [[parsed groups]] (walk-file parsed file-path (collect-handlers groups))))
                      (apply merge-with into))))))))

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
     :result result}))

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
  Returns {:declarations :usages :dynamic-sites} across all files. With a `recorder`, the
  time discovery and each file took is added to it. Up to `jobs` files are read at once,
  one by default."
  ([source enabled-groups] (analyze-project source enabled-groups nil))
  ([source enabled-groups recorder] (analyze-project source enabled-groups recorder 1))
  ([{:keys [path text]} enabled-groups recorder jobs]
   (let [discover #(fs/source-paths path (enabled-extensions enabled-groups))
         files (if recorder (timings/timed recorder :discovery discover) (discover))]
     (binding [*out* *err*]
       (println (str "Analyzing " (count files) " files under " text " ...")))
     (let [results (analyze-files files enabled-groups recorder jobs)]
       {:declarations (mapcat :declarations results)
        :usages (mapcat :usages results)
        :dynamic-sites (mapcat :dynamic-sites results)}))))

(defn descendant-locs
  "Return the locs strictly inside `loc`, confined to it."
  [loc]
  (let [inside? (fn [candidate]
                  (loop [current candidate]
                    (cond
                      (nil? current) false
                      (identical? (z/node current) (z/node loc)) true
                      :else (recur (z/up current)))))]
    (take-while #(and % (not (z/end? %)) (inside? %))
                (rest (iterate #(some-> % z/next) loc)))))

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
