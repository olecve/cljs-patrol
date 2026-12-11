(ns cljs-patrol.groups.idioms
  "Rule group: code a core idiom says more plainly.

  Nested calls a threading macro would read top to bottom, a short thread that reads
  more simply nested, a `cond` closing on an
  `:else nil` it returns anyway, an `if` or `when` testing a `not`, an `into` from a
  collection into an empty vector or set, a `+` or `-` of a literal `1`, a `not` of an
  `=`, a `vec` of a `map` or `filter`, and a binding with a leading `!`. Each rule
  reports only what it can rewrite without a judgement call.

  For a thread, every step passes the call below it in the slot a thread fills, the first
  argument for `->` or the last for `->>`, so the rewrite expands back to exactly the code
  that was written. That slot also has to be where the function takes its data:
  `(get-in db (path))` nests a call, but the call is the path, and threading the path
  reads backwards. So a step with more than one argument counts only for a function whose
  data slot is known: a core or `clojure.string` function, or a `.method` call.

  Every head is also known to be a function. Threading cannot change what a macro does,
  but it changes how it reads: `(-> xs sort vec delay)` looks like four steps run in order,
  while the `delay` defers the other three. A head the scan cannot vouch for, a library var
  or a local, ends the chain, which gives up some findings so that none of them is a
  judgement call."
  (:require
   [cljs-patrol.group :as group]
   [cljs-patrol.heads :as heads]
   [cljs-patrol.parser :as parser]
   [clojure.string :as str]
   [rewrite-clj.node :as n]
   [rewrite-clj.parser :as p]
   [rewrite-clj.zip :as z]))

(def ^:private core-fns
  "Functions of `clojure.core` / `cljs.core` that a one-argument call reads as one step."
  #{"first" "second" "last" "rest" "next" "butlast" "ffirst" "fnext" "nfirst" "nnext"
    "count" "seq" "vec" "set" "keys" "vals" "sort" "distinct" "dedupe" "reverse" "flatten"
    "frequencies" "shuffle" "peek" "pop" "key" "val" "meta" "doall" "range"
    "name" "namespace" "keyword" "symbol" "str" "inc" "dec" "int" "long" "double" "abs"
    "not" "boolean" "some?" "nil?" "empty?" "not-empty" "true?" "false?"
    "zero?" "pos?" "neg?" "even?" "odd?" "deref" "realized?"
    "clj->js" "js->clj" "array-seq" "into-array" "to-array"
    "parse-long" "parse-double" "parse-boolean" "parse-uuid"})

(def ^:private higher-order-fns
  #{"map" "mapv" "filter" "filterv" "remove" "keep" "keep-indexed" "map-indexed"
    "mapcat" "reduce" "reduce-kv" "some" "every?" "not-any?" "sort-by" "group-by"
    "partition-by" "take-while" "drop-while" "run!"})

(def ^:private string-fns
  "Functions of `clojure.string` that a one-argument call reads as one step."
  #{"lower-case" "upper-case" "capitalize" "trim" "triml" "trimr" "trim-newline" "blank?"
    "split-lines"})

(def ^:private data-slots
  "Where a function of more than one argument takes its data, and the argument counts it does so at.

  Keyed by library and name. A count outside the set has no data slot a thread can fill:
  `(map f)` is a transducer, and `(map f xs ys)` maps over two collections."
  {[:core "map"] [:last #{2}]
   [:core "mapv"] [:last #{2}]
   [:core "mapcat"] [:last #{2}]
   [:core "map-indexed"] [:last #{2}]
   [:core "filter"] [:last #{2}]
   [:core "filterv"] [:last #{2}]
   [:core "remove"] [:last #{2}]
   [:core "keep"] [:last #{2}]
   [:core "keep-indexed"] [:last #{2}]
   [:core "take"] [:last #{2}]
   [:core "drop"] [:last #{2}]
   [:core "take-while"] [:last #{2}]
   [:core "drop-while"] [:last #{2}]
   [:core "take-last"] [:last #{2}]
   [:core "drop-last"] [:last #{2}]
   [:core "sort"] [:last #{2}]
   [:core "sort-by"] [:last #{2 3}]
   [:core "group-by"] [:last #{2}]
   [:core "partition"] [:last #{2 3 4}]
   [:core "partition-all"] [:last #{2 3}]
   [:core "partition-by"] [:last #{2}]
   [:core "interpose"] [:last #{2}]
   [:core "some"] [:last #{2}]
   [:core "every?"] [:last #{2}]
   [:core "not-any?"] [:last #{2}]
   [:core "reduce"] [:last #{2 3}]
   [:core "into"] [:last #{2 3}]
   [:core "cons"] [:last #{2}]
   [:string "join"] [:last #{2}]
   [:core "get"] [:first #{2 3}]
   [:core "get-in"] [:first #{2 3}]
   [:core "assoc"] [:first #(and (>= % 3) (odd? %))]
   [:core "assoc-in"] [:first #{3}]
   [:core "update"] [:first #(>= % 3)]
   [:core "update-in"] [:first #(>= % 3)]
   [:core "dissoc"] [:first #(>= % 2)]
   [:core "select-keys"] [:first #{2}]
   [:core "merge"] [:first #(>= % 2)]
   [:core "conj"] [:first #(>= % 2)]
   [:core "disj"] [:first #(>= % 2)]
   [:core "contains?"] [:first #{2}]
   [:core "find"] [:first #{2}]
   [:core "nth"] [:first #{2 3}]
   [:core "subs"] [:first #{2 3}]
   [:core "update-vals"] [:first #{2}]
   [:core "update-keys"] [:first #{2}]
   [:string "split"] [:first #{2 3}]
   [:string "replace"] [:first #{3}]
   [:string "replace-first"] [:first #{3}]
   [:string "starts-with?"] [:first #{2}]
   [:string "ends-with?"] [:first #{2}]
   [:string "includes?"] [:first #{2}]
   [:string "index-of"] [:first #{2 3}]})

(defn- function-data-slot [library name higher-order-weight]
  (or (get data-slots [library name])
      (when (and (= :core library) (> higher-order-weight 1))
        (get {"reduce-kv" [:last #{3}]
              "run!" [:last #{2}]}
             name))))

(def ^:private core-namespaces #{"clojure.core" "cljs.core"})

(defn- wrapper?
  "True when a call named head-name turns what it wraps into a test or an empty-or-nil.

  Ending a thread, one reads worse than wrapped around it: `(not (str/blank? (:title m)))`
  threads to `(-> m :title str/blank? not)`, and `(contains? (set ids) id)` to
  `(-> ids set (contains? id))`. At the top of what would be threaded, one is not counted
  toward the chain, whether or not something the chain stops at sits above it:
  `(is (nil? (:id (first xs))))` reads no better as `(is (-> xs first :id nil?))`. A
  predicate is a name ending in `?`; `not`, `boolean`, `seq`, `not-empty` and `some` are the
  others."
  [head-name]
  (boolean
   (when head-name
     (or (str/ends-with? head-name "?")
         (contains? #{"not" "boolean" "seq" "not-empty" "some"} head-name)))))

(defn- code-children
  "Return the child nodes of node other than whitespace, or nil when one is a comment or `#_`.

  Neither has a place in a thread, and either can stand where an argument would, so a call
  holding one is not read as a step at all."
  [node]
  (let [children (remove n/whitespace? (n/children node))]
    (when-not (some #(contains? #{:comment :uneval} (n/tag %)) children)
      children)))

(defn- index-in-parent
  "Return the position of loc among its parent's children, the head at 0, or nil."
  [loc]
  (when-let [parent (z/up loc)]
    (->> (heads/code-forms (z/node parent))
         (keep-indexed (fn [i child] (when (identical? child (z/node loc)) i)))
         first)))

(def ^:private threading-heads
  "Forms that pass every step after the first an argument the step does not write out."
  #{"->" "->>" "some->" "some->>" "doto" ".."})

(def ^:private conditional-threading-heads
  "Forms that pass that argument only to the step of each test-and-step pair."
  #{"cond->" "cond->>"})

(def ^:private first-slot-threading-heads
  "Threads that pass their value as the first argument, so each step takes one argument more than it writes."
  #{"->" "some->" "doto" ".." "cond->"})

(defn- spliced?
  "True when loc is an element of a `#?@` splice, which lands where the source does not show."
  [loc]
  (let [vector-loc (z/up loc)
        branch-loc (some-> vector-loc z/up)
        reader-loc (some-> branch-loc z/up)]
    (and (= :vector (some-> vector-loc z/tag))
         (= :list (some-> branch-loc z/tag))
         (= :reader-macro (some-> reader-loc z/tag))
         (str/starts-with? (z/string reader-loc) "#?@"))))

(defn- threaded-step?
  "True when loc is a step of a threading form, so it takes an argument it does not show.

  `(doto cell (.setCellValue (double x)))` calls `.setCellValue` with two arguments. A
  `cond->` test takes none, and an `as->` step writes its argument out. Metadata and a
  reader conditional around loc do not move it, and a form spliced in by `#?@` may land
  anywhere, so it counts as a step. A threading form that is itself a step of a first-slot
  thread takes one argument more than it writes, so its steps sit one further along: the
  `if` of `(-> m (cond-> flag (if a b)))` is a step."
  [loc]
  (let [at (heads/site loc)
        head (heads/parent-head loc)]
    (cond
      (spliced? at) true
      (not (or (contains? threading-heads head) (contains? conditional-threading-heads head))) false
      :else (let [thread-loc (z/up at)
                  index (+ (index-in-parent at)
                           (if (and (contains? first-slot-threading-heads (heads/parent-head thread-loc))
                                    (threaded-step? thread-loc))
                             1
                             0))]
              (or (and (contains? threading-heads head) (>= index 2))
                  (and (contains? conditional-threading-heads head) (>= index 3) (odd? index)))))))

(defn- class-name? [segment]
  (let [initial (first segment)]
    (boolean (and initial (Character/isUpperCase (char initial))))))

(defn- interop-or-host?
  "True when sym-str names a host call: `.method`, `.-field`, `Ctor.`, `js/f` or `Class/static`.

  A qualifier names a class when its last segment is capitalized, `java.util.UUID/randomUUID`
  as much as `ImageIO/read`; a lower-case one, `some.lib/f`, is a namespace. `..` is the
  member-access threading macro, not a member."
  [sym-str]
  (let [slash (str/index-of sym-str "/")
        qualifier (when (and slash (pos? slash)) (subs sym-str 0 slash))]
    (boolean
     (and (not= ".." sym-str)
          (or (and (str/starts-with? sym-str ".") (> (count sym-str) 1))
              (and (str/ends-with? sym-str ".") (> (count sym-str) 1) (nil? slash))
              (= "js" qualifier)
              (class-name? (some-> qualifier (str/split #"\.") last)))))))

(defn- describe-var
  "Classify the var full-ns/var-name: core or `clojure.string`, or a var to look up."
  [full-ns var-name]
  (cond
    (core-namespaces full-ns) {:kind :core
                               :library :core
                               :name var-name}
    (= "clojure.string" full-ns) {:kind :core
                                  :library :string
                                  :name var-name}
    :else {:kind :var
           :var (keyword full-ns var-name)}))

(defn- describe-name
  "Keep namespace candidates until project definitions can distinguish their own vars from core."
  [unqualified-name loc ns-info]
  {:kind :local
   :vars (mapv #(keyword (:ns-name %) unqualified-name) (parser/ns-infos-at loc ns-info))
   :name unqualified-name})

(defn- describe-head
  "Classify the head of a call by what the analysis needs to know about it.

  `:keyword` and `:host` are functions wherever they are used, and `:core` names a function
  of `clojure.core` or `clojure.string`. `:var` resolves to a namespace's var, a function
  only if the project defines it with `defn`. `:local` is unqualified and unreferred: the
  project's own definition in this namespace decides, and failing one it is read as core.
  `:other` is everything else. Explicit and implicit core refers keep their descriptions
  until project definitions can confirm that they resolve to the same var."
  [loc ns-info]
  (let [infos (parser/ns-infos-at loc ns-info)
        descriptions
        (mapv
         (fn [info]
           (let [text (parser/raw loc)
                 sym (parser/sym-name loc)
                 imported (when sym
                            (or (parser/resolve-full-symbol text info)
                                (parser/resolve-full-symbol text (parser/macro-imports info))))]
             (cond
               (parser/kw-node? loc) {:kind :keyword}
               (nil? sym) {:kind :other}
               imported (describe-var (namespace imported) (name imported))
               (interop-or-host? text) {:kind :host
                                        :method? (str/starts-with? text ".")}
               (and (str/includes? text "/") (pos? (str/index-of text "/")))
               (let [[full-ns var-name] (str/split text #"/" 2)]
                 (describe-var full-ns var-name))
               :else (describe-name text loc ns-info))))
         infos)
        target (fn [head info]
                 (if (and (= :local (:kind head))
                          (not (heads/core-name-shadowed? info (:name head))))
                   {:kind :core
                    :library :core
                    :name (:name head)}
                   head))]
    (cond
      (apply = descriptions) (first descriptions)
      (apply = (map target descriptions infos))
      (assoc (->> descriptions
                  (filter #(= :local (:kind %)))
                  first) :alternatives descriptions)
      :else {:kind :other})))

(defn- call-arguments
  "Return the argument locs of a list or `#(…)` with a token head, or nil."
  [loc]
  (let [children (code-children (z/node loc))]
    (when (and (seq children)
               (= :token (n/tag (first children)))
               (not (contains? #{"quote" "comment"} (parser/sym-name (z/down loc)))))
      (->> loc z/down parser/right-siblings vec))))

(declare locally-bound?)

(defn- uncached-data-slot
  "Return [direction argument-loc head] for the argument loc threads, or nil when it threads none.

  One argument threads either way, `:either`. With more, the head's data slot decides:
  `:last` for `(map f xs)`, `:first` for `(get m k)` and a method call. Which function the
  head names, and whether it takes this many arguments, is settled once every file is
  read; this reads it as core unless the namespace says otherwise, and a head that turns
  out to be something else ends the chain. An unqualified name a form above binds is a
  local, and core's data slot says nothing about it: `(filter g xs)` threads nothing once
  `filter` is destructured. A local called with one argument still threads, since a local
  is never a macro."
  [loc ns-info higher-order-weight]
  (when-let [arguments (seq (call-arguments loc))]
    (let [{:keys [kind library name method?]
           :as head} (describe-head (z/down loc) ns-info)]
      (if (= 1 (count arguments))
        [:either (first arguments) head]
        (let [[direction] (when (and (contains? #{:core :local} kind)
                                     (not (and (= :local kind) (locally-bound? loc name))))
                            (function-data-slot (or library :core) name higher-order-weight))]
          (cond
            direction [direction (if (= :last direction) (last arguments) (first arguments)) head]
            (and (= :host kind) method?) [:first (first arguments) head]))))))

(defn- data-slot [loc ns-info higher-order-weight]
  (let [^java.util.IdentityHashMap cache @(parser/file-state [::data-slots higher-order-weight]
                                                             (java.util.IdentityHashMap.))
        node (z/node loc)]
    (if (.containsKey cache node)
      (.get cache node)
      (let [slot (uncached-data-slot loc ns-info higher-order-weight)]
        (.put cache node slot)
        slot))))

(defn- link-shaped?
  "True when loc has the shape of a link, whatever its head.

  A link is a list that is not a step of a threading form and not the list a reader
  conditional holds, `#?(:clj x)` reading as `(:clj x)`. A `#(…)` is a function value
  wherever it is an argument, so it can only start a chain."
  [loc]
  (and (= :list (z/tag loc))
       (not= :reader-macro (some-> loc z/up z/tag))
       (not (threaded-step? loc))))

(defn- inner-link?
  "True when loc, a call, is a link the chain above it walks into, so no chain starts at loc."
  [loc ns-info higher-order-weight]
  (let [parent (z/up loc)]
    (boolean
     (and parent
          (link-shaped? loc)
          (or (link-shaped? parent) (= :fn (z/tag parent)))
          (identical? (z/node loc) (some-> (data-slot parent ns-info higher-order-weight) second z/node))))))

(def ^:private literal-reader-tags #{"#js" "#inst" "#uuid"})

(defn- literal?
  "True when loc is written out as a value: a string, number, keyword, quoted form, or collection literal."
  [loc]
  (case (z/tag loc)
    (:map :vector :set :multi-line :regex :quote) true
    :token (not (symbol? (try (z/sexpr loc) (catch Exception _ nil))))
    :reader-macro (boolean (some #(str/starts-with? (z/string loc) %) literal-reader-tags))
    false))

(declare
 eager-call
 vec-of-eager-call
 vec-of-map-filter-hint
 vec-of-map-filter?)

(def ^:private unsafe-thread-tags
  #{:comment :uneval :reader-macro :meta :meta* :raw-meta :namespaced-map :quote :syntax-quote})

(def ^:private arrow-names #{"->" "->>"})

(defn- token-summary [root]
  (let [nodes (java.util.IdentityHashMap.)
        non-head (volatile! #{})
        non-call (volatile! #{})
        namespaces (volatile! 0)
        switches (volatile! false)]
    (letfn [(visit [node parent index quoted? parent-arrow?]
              (let [children (when (n/inner? node) (->> (n/children node)
                                                        (remove n/whitespace?)
                                                        vec))
                    head (when (contains? #{:list :fn} (n/tag node))
                           (some-> children first heads/token-value))
                    quoted? (or quoted? (contains? #{:quote :syntax-quote :uneval} (n/tag node))
                                (contains? #{'quote 'comment} head))
                    value (heads/token-value node)
                    head? (and (contains? #{:list :fn} (some-> parent n/tag)) (zero? index) (not quoted?))
                    step? (and parent-arrow? (>= index 2) (not quoted?))
                    arrow? (and (symbol? head) (contains? arrow-names (name head)))
                    descendants (mapv #(visit %1 node %2 quoted? arrow?) children (range))]
                (when (and (symbol? head) (= "ns" (name head))) (vswap! namespaces inc))
                (when (and (symbol? head) (= "in-ns" (name head))) (vreset! switches true))
                (when (symbol? value)
                  (when-not head? (vswap! non-head conj (name value)))
                  (when-not (or head? step?) (vswap! non-call conj (name value))))
                (let [summary {:index index
                               :children children
                               :params-index (->> children
                                                  (keep-indexed #(when (= :vector (n/tag %2)) %1))
                                                  first)
                               :unsafe? (boolean (or (contains? unsafe-thread-tags (n/tag node))
                                                     (some :unsafe? descendants)))
                               :reader? (boolean (or (= :reader-macro (n/tag node))
                                                     (some :reader? descendants)))}]
                  (.put nodes node summary)
                  summary)))]
      (visit root nil 0 false false))
    {:nodes nodes
     :non-head @non-head
     :non-call @non-call
     :arrows-unsafe? (boolean (or @switches (> @namespaces 1) (some @non-head arrow-names)))}))

(defn- file-tokens [loc]
  @(deref (parser/file-state ::tokens (delay (token-summary (z/root loc))))))

(defn- node-summary [loc]
  (.get ^java.util.IdentityHashMap (:nodes (file-tokens loc)) (z/node loc)))

(defn- locally-bound? [loc name]
  (let [^java.util.IdentityHashMap cache @(parser/file-state ::bound-names (java.util.IdentityHashMap.))]
    (boolean
     (some (fn [form]
             (when (contains? #{:list :fn} (z/tag form))
               (let [node (z/node form)
                     names (if (.containsKey cache node)
                             (.get cache node)
                             (let [names (heads/form-bound-names form)]
                               (.put cache node names)
                               names))]
                 (contains? names name))))
           (take-while some? (iterate z/up (z/up loc)))))))

(defn- namespace-vars [loc ns-info name]
  (mapv #(keyword (:ns-name %) name) (parser/ns-infos-at loc ns-info)))

(defn- certain-head [loc ns-info]
  (when (= :token (some-> loc z/tag))
    (let [written (parser/raw loc)
          value (heads/token-value (z/node loc))
          head (assoc (describe-head loc ns-info) :namespace-vars (when (symbol? value)
                                                                    (namespace-vars loc ns-info (name value))))]
      (if (and (symbol? value)
               (or (contains? (:non-call (file-tokens loc)) (name value))
                   (and (nil? (namespace value)) (locally-bound? loc (name value)))))
        {:kind :other}
        (if (= :local (:kind head))
          (if (every? #(not (heads/core-name-shadowed? % written)) (parser/ns-infos-at loc ns-info))
            (assoc head :library :core :certain-core? true)
            {:kind :other})
          head)))))

(defn- bonus-head [loc ns-info higher-order-weight head]
  (when (and (> higher-order-weight 1) (contains? higher-order-fns (:name head)))
    (let [tokens (file-tokens loc)
          value (heads/token-value (z/node loc))
          qualifier (when (symbol? value) (namespace value))
          infos (if-let [platforms (:platform-ns-info ns-info)] (vals platforms) [ns-info])]
      (when (and (not (:arrows-unsafe? tokens))
                 (not (contains? (:non-head tokens) (name value)))
                 (or (nil? qualifier) (contains? core-namespaces qualifier)
                     (every? #(= "clojure.core" (get (:aliases %) qualifier)) infos))
                 (not (:reader? (node-summary (z/up loc)))))
        (certain-head loc ns-info)))))

(defn- level [loc ns-info higher-order-weight [direction argument head]]
  (let [arguments (call-arguments loc)]
    {:head head
     :bonus-head (bonus-head (z/down loc) ns-info higher-order-weight head)
     :vec-of-eager-call (vec-of-eager-call loc ns-info)
     :direction direction
     :arity (count arguments)
     :fn-literal? (= :fn (z/tag loc))
     :literal-argument? (literal? argument)
     :head-text (parser/raw (z/down loc))
     :head-name (parser/sym-name (z/down loc))
     :other-arguments (->> arguments
                           (remove #(identical? (z/node %) (z/node argument)))
                           (mapv z/string))
     :argument-text (z/string argument)
     :form-text (z/string loc)
     :position (parser/position loc)}))

(def ^:private unevaluated-tags #{:quote :syntax-quote :unquote :unquote-splicing :uneval})

(defn- unevaluated?
  "True when loc is quoted, discarded, or inside `(quote …)` or `(comment …)`."
  [loc]
  (loop [current (z/up loc)]
    (cond
      (nil? current) false
      (contains? unevaluated-tags (z/tag current)) true
      (and (= :list (z/tag current))
           (contains? #{"quote" "comment"} (some-> current z/down parser/sym-name))) true
      :else (recur (z/up current)))))

(defn- chain-levels [loc ns-info higher-order-weight]
  (when-let [slot (data-slot loc ns-info higher-order-weight)]
    (loop [current loc
           current-slot slot
           found []]
      (let [found (conj found (level current ns-info higher-order-weight current-slot))
            argument (second current-slot)
            next-slot (when (link-shaped? argument) (data-slot argument ns-info higher-order-weight))]
        (if next-slot
          (recur argument next-slot found)
          found)))))

(defn- chain-candidate
  "Record the longest run of calls each threading the one below it, starting at loc, or nil.

  Whether each head is a function is decided once every file has been read, since a
  head may name a var defined in another one. A run whose maximum possible weight is below
  min-calls is dropped here: setting a head aside later only shortens it. Each loc's data
  slot is read once."
  [min-calls higher-order-weight loc ns-info file]
  (when (and (or (link-shaped? loc) (= :fn (z/tag loc)))
             (not (inner-link? loc ns-info higher-order-weight)))
    (let [levels (chain-levels loc ns-info higher-order-weight)]
      (when (and (>= (*' higher-order-weight (count levels)) min-calls) (not (unevaluated? loc)))
        {:type ::chain
         :output-arrows-safe? (when (> higher-order-weight 1)
                                (->> arrow-names
                                     (map (fn [arrow]
                                            [arrow (and (not (locally-bound? loc arrow))
                                                        (every? #(not (heads/core-name-shadowed? % arrow))
                                                                (parser/ns-infos-at loc ns-info)))]))
                                     (into {})))
         :output-arrow-vars (when (> higher-order-weight 1)
                              (->> arrow-names
                                   (map (fn [arrow] [arrow (namespace-vars loc ns-info arrow)]))
                                   (into {})))
         :levels levels
         :file file
         :test (parser/top-level-name loc)}))))

(def ^:private def-kinds
  {"defn" :fn
   "defn-" :fn
   "defmulti" :fn
   "defmacro" :macro})

(defn- definition
  "Record what a top-level `def`-like form defines, or nil.

  A `defmethod` adds a method to a var that exists already, and defines nothing."
  [list-loc ns-info file]
  (let [head (some-> list-loc z/down parser/sym-name)]
    (when (and head
               (str/starts-with? head "def")
               (not= "defmethod" head)
               (= :forms (some-> list-loc z/up z/tag)))
      (when-let [defined (some-> (parser/declared-name-loc list-loc) parser/sym-name)]
        (for [info (parser/ns-infos-at list-loc ns-info)]
          {:type ::definition
           :var (keyword (:ns-name info) defined)
           :kind (get def-kinds head :other)
           :file file})))))

(defn- short-thread-definition [loc ns-info]
  (let [head (some-> loc z/down parser/sym-name)]
    (when (and head (str/starts-with? head "def") (not= "defmethod" head))
      (when-let [defined (some-> (parser/declared-name-loc loc) parser/sym-name)]
        {:type ::short-thread-definition
         :vars (namespace-vars loc ns-info defined)}))))

(defn- always-true?
  "True when node is a test no value can fail: a keyword or `true`."
  [node]
  (and (= :token (n/tag node))
       (let [value (n/sexpr node)]
         (or (keyword? value) (true? value)))))

(defn- written-nil? [node]
  (and (= :token (n/tag node))
       (nil? (n/sexpr node))))

(defn- written-true? [node]
  (= "true" (n/string node)))

(defn- case-test?
  "True when loc is a test of the `case` it sits in."
  [loc]
  (boolean
   (when (= "case" (heads/parent-head loc))
     (let [index (index-in-parent (heads/site loc))
           size (->> (heads/site loc) z/up z/node heads/code-forms count)]
       (and (even? index)
            (not (and (odd? size) (= index (dec size)))))))))

(defn- case-constant?
  "True when loc is a test of a `case` or sits inside one, `[(f x)]` or `((f x) y)`: data and no call."
  [loc]
  (boolean (some case-test? (take-while some? (iterate z/up loc)))))

(defn- member-position?
  "True when loc names a member of `.` or `..`, `(. o (cond a b))` calling a method `cond`."
  [loc]
  (and (contains? #{"." ".."} (heads/parent-head loc))
       (>= (index-in-parent (heads/site loc)) 2)))

(defn- core-name-unshadowed?
  "True when no name the ns form takes and no local above loc hides core's unqualified-name."
  [loc ns-info unqualified-name]
  (true? (parser/with-ns-infos
           loc ns-info
           #(not (or (heads/core-name-shadowed? % unqualified-name)
                     (heads/locally-bound? loc unqualified-name))))))

(defn- core-call-head
  "Return the head of loc when it may call core's core-name, or nil.

  Whether the head is core's is settled once every file is read, since the namespace may
  define the name itself. An unqualified head is core's only when the ns form names it
  nowhere and nothing above binds it, and only a list in call position counts: a method a
  `reify` defines, a member of `..` and a `case` constant list are no calls."
  [loc ns-info core-name]
  (when (= core-name (some-> loc z/down parser/sym-name))
    (let [head (describe-head (z/down loc) ns-info)]
      (when (and (= core-name (:name head))
                 (or (not= :local (:kind head)) (core-name-unshadowed? loc ns-info core-name))
                 (not (heads/method-definition? loc))
                 (not (member-position? loc))
                 (not (case-constant? loc))
                 (not (unevaluated? loc)))
        head))))

(defn- else-nil-candidate
  "Record a `cond` whose last clause pairs an always-true test with `nil`, or nil."
  [loc ns-info file]
  (when-let [head (core-call-head loc ns-info "cond")]
    (let [arguments (rest (heads/code-forms (z/node loc)))
          [test-node value-node] (take-last 2 arguments)]
      (when (and (>= (count arguments) 4)
                 (even? (count arguments))
                 (always-true? test-node)
                 (written-nil? value-node))
        {:type ::else-nil
         :head head
         :head-text (z/string (z/down loc))
         :fn-literal? (= :fn (z/tag loc))
         :first-clause (->> arguments
                            (take 2)
                            (map n/string))
         :clauses-between (- (quot (count arguments) 2) 2)
         :else-text (n/string test-node)
         :position (parser/position loc)
         :file file
         :test (parser/top-level-name loc)}))))

(def ^:private negatable-forms
  "Forms a `not` around the test folds into, with the form that folds it and the argument counts they take."
  {"if" ["if-not" #{2 3}]
   "when" ["when-not" any?]})

(defn- equality-call?
  "True when node is a list headed by a symbol named `=`, from whichever namespace."
  [node]
  (and (= :list (n/tag node))
       (let [head (some-> (first (heads/code-forms node)) heads/token-value)]
         (and (symbol? head) (= "=" (name head))))))

(defn- negated-equality-candidate
  "Record a `not` of an `=` call, or nil.

  `not=` is defined as `(not (= x y))` and `(not (apply = x y more))`, and as `false` for
  one argument, so the rewrite holds for any arguments, a reader conditional among them
  included. Metadata or a reader conditional around the
  `=` hides what it is, and a step of a thread takes an argument the `not` does not show."
  [loc ns-info file]
  (when-let [head (core-call-head loc ns-info "not")]
    (let [[equality & more] (rest (heads/code-forms (z/node loc)))]
      (when (and equality
                 (empty? more)
                 (equality-call? equality)
                 (>= (count (heads/code-forms equality)) 3)
                 (not (threaded-step? loc))
                 (core-name-unshadowed? loc ns-info "not="))
        (let [equality-loc (->> loc z/down parser/right-siblings
                                (filter #(identical? equality (z/node %)))
                                first)]
          (when-let [equality-head (core-call-head equality-loc ns-info "=")]
            {:type ::negated-equality
             :head head
             :equality-head equality-head
             :not-equal-head (describe-name "not=" loc ns-info)
             :fn-literal? (= :fn (z/tag loc))
             :head-text (z/string (z/down loc))
             :equality-text (n/string equality)
             :arguments (->> equality heads/code-forms rest (map n/string))
             :position (parser/position loc)
             :file file
             :test (parser/top-level-name loc)}))))))

(defn- negated-test-candidate
  "Record an `if` or `when` whose test is a call of `not`, or nil.

  The form the finding asks for, `if-not` or `when-not`, has to be core's too. A step of a
  thread takes its test from the thread, so its first argument is no test. A reader
  conditional the `not` holds may read as nothing on one platform, where `(not)` and
  `when-not` part ways. A `not` of an `=` that `negated-equality` reports is its, whose
  `not=` fix keeps the `if` or `when`, so the `not` is read for that rule here too."
  [loc ns-info file]
  (let [form-name (some-> loc z/down parser/sym-name)
        [folded-name arity?] (get negatable-forms form-name)]
    (when-let [head (when folded-name (core-call-head loc ns-info form-name))]
      (let [[test-node & body] (rest (heads/code-forms (z/node loc)))]
        (when (and (arity? (inc (count body)))
                   (= :list (some-> test-node n/tag))
                   (not (threaded-step? loc))
                   (core-name-unshadowed? loc ns-info folded-name))
          (let [test-loc (->> loc z/down parser/right-siblings
                              (filter #(identical? test-node (z/node %)))
                              first)
                [negated & more] (rest (heads/code-forms test-node))]
            (when-let [not-head (when (and negated
                                           (empty? more)
                                           (not= :reader-macro (n/tag negated)))
                                  (core-call-head test-loc ns-info "not"))]
              {:type ::negated-test
               :equality (negated-equality-candidate test-loc ns-info file)
               :form-name form-name
               :folded-name folded-name
               :head head
               :not-head not-head
               :folded-head (describe-name folded-name loc ns-info)
               :head-text (z/string (z/down loc))
               :fn-literal? (= :fn (z/tag loc))
               :test-text (n/string test-node)
               :negated-text (n/string negated)
               :body (map n/string body)
               :position (parser/position loc)
               :file file
               :test (parser/top-level-name loc)})))))))

(def ^:private into-empty-builders
  "Empty collection literals `into` can fill, with the core function that builds the same collection."
  {:vector "vec"
   :set "set"})

(def ^:private fresh-collection-fns
  "Core functions that return a seq or a new plain vector, list, hash set or hash map.

  Never an array, which `vec` aliases where `into` copies it; never a set, which `set`
  returns as it is where `into` builds a hash set, a sorted one included; and never a
  reducible `vec` and `set` cannot read. `conj` and `merge` are not among them: given one
  argument, they return it."
  #{"map" "mapcat" "map-indexed" "filter" "remove" "keep" "keep-indexed" "concat" "distinct"
    "dedupe" "keys" "vals" "range" "repeat" "take" "drop" "take-while" "drop-while" "take-last"
    "drop-last" "butlast" "rest" "next" "sort" "sort-by" "reverse" "partition" "partition-all"
    "partition-by" "interpose" "interleave" "flatten" "cons" "list" "vector" "hash-set"
    "tree-seq" "re-seq" "zipmap" "group-by" "frequencies" "select-keys"})

(defn- fresh-source
  "Return what vouches that node, the source of an `into`, reads the same to `vec` or `set`, or nil.

  A collection literal vouches for itself, as `:literal`. A call vouches through its head,
  which has to settle as one of the core functions in `fresh-collection-fns`."
  [node source-loc ns-info]
  (case (n/tag node)
    (:vector :map :set :quote) :literal
    :list (let [head-name (some-> source-loc z/down parser/sym-name)]
            (when (contains? fresh-collection-fns head-name)
              (core-call-head source-loc ns-info head-name)))
    nil))

(defn- into-empty-candidate
  "Record an `into` from one collection into an empty vector or set literal, or nil.

  `vec` aliases an array, and `set` returns a set as it is, a sorted one included, where
  `into` builds a new collection either way. So it counts only where the source is a
  literal or a call `fresh-source` vouches for. A step of a thread takes its source from
  the thread."
  [loc ns-info file]
  (when-let [head (core-call-head loc ns-info "into")]
    (let [[target source & more] (rest (heads/code-forms (z/node loc)))
          builder (get into-empty-builders (some-> target n/tag))]
      (when (and builder
                 source
                 (empty? more)
                 (empty? (heads/code-forms target))
                 (not (threaded-step? loc))
                 (core-name-unshadowed? loc ns-info builder))
        (let [source-loc (->> loc z/down parser/right-siblings
                              (filter #(identical? source (z/node %)))
                              first)
              vouch (fresh-source source source-loc ns-info)]
          (when vouch
            {:type ::into-empty
             :builder builder
             :head head
             :builder-head (describe-name builder loc ns-info)
             :source-head (when (map? vouch) vouch)
             :eager-call (when (= "vec" builder) (eager-call source-loc ns-info 0))
             :fn-literal? (= :fn (z/tag loc))
             :head-text (z/string (z/down loc))
             :target-text (n/string target)
             :source-text (n/string source)
             :position (parser/position loc)
             :file file
             :test (parser/top-level-name loc)}))))))

(def ^:private one-steps
  "Arithmetic a trailing literal `1` turns into a step by one, with the core function that takes it."
  {"+" "inc"
   "-" "dec"})

(defn- plus-minus-one-candidate
  "Record a call adding `1` to one argument or subtracting `1` from it, or nil.

  Only a trailing `1` counts: in ClojureScript, `(+ 1 s)` puts the `1` before a string `s`
  where `inc` puts it after. A number operand is arithmetic spelled out, `(+ 30 1)` beside
  a `(+ 200 10)`, and no step. A reader conditional may read as nothing on one platform,
  where `(+ 1)` and `(inc)` part ways, and a step of a thread takes its operand from the
  thread."
  [loc ns-info file]
  (let [head-name (some-> loc z/down parser/sym-name)
        step-name (get one-steps head-name)]
    (when-let [head (when step-name (core-call-head loc ns-info head-name))]
      (let [[operand one & more] (rest (heads/code-forms (z/node loc)))]
        (when (and one
                   (empty? more)
                   (= "1" (n/string one))
                   (not= :reader-macro (n/tag operand))
                   (not (and (= :token (n/tag operand)) (number? (n/sexpr operand))))
                   (not (threaded-step? loc))
                   (core-name-unshadowed? loc ns-info step-name))
          {:type ::plus-minus-one
           :head-name head-name
           :step-name step-name
           :head head
           :step-head (describe-name step-name loc ns-info)
           :fn-literal? (= :fn (z/tag loc))
           :head-text (z/string (z/down loc))
           :operand-text (n/string operand)
           :position (parser/position loc)
           :file file
           :test (parser/top-level-name loc)})))))

(defn- written-reader-conditional? [node]
  (and (= :reader-macro (n/tag node))
       (str/starts-with? (n/string node) "#?")))

(def ^:private plain-threads
  "Conditional threads, with the thread that runs the same steps whatever the tests."
  {"cond->" "->"
   "cond->>" "->>"})

(defn- true-clause-candidate
  "Record a `cond->` or `cond->>` holding a clause whose test is `true`, or nil.

  A `#?@` splice may move the clauses, so a form holding a `#?` or `#?@` among them is
  left alone. A step of a thread writes whole pairs, so its clause count is odd and it
  is left alone."
  [loc ns-info file]
  (let [form-name (some-> loc z/down parser/sym-name)
        thread-name (get plain-threads form-name)]
    (when-let [head (when thread-name (core-call-head loc ns-info form-name))]
      (let [[expression & clauses] (rest (heads/code-forms (z/node loc)))
            pairs (partition 2 clauses)
            [before-true true-pairs] (split-with (comp (complement written-true?) first) pairs)
            steps (->> true-pairs
                       (filter (comp written-true? first))
                       (mapv (comp n/string second)))]
        (when (and (even? (count clauses))
                   (seq steps)
                   (not-any? written-reader-conditional? (cons expression clauses))
                   (core-name-unshadowed? loc ns-info thread-name))
          {:type ::true-clause
           :form-name form-name
           :thread-name thread-name
           :head head
           :thread-head (describe-name thread-name loc ns-info)
           :head-text (z/string (z/down loc))
           :fn-literal? (= :fn (z/tag loc))
           :expression-text (n/string expression)
           :steps steps
           :leading? (every? (comp written-true? first) (take (count steps) pairs))
           :before (count before-true)
           :after (dec (count true-pairs))
           :position (parser/position loc)
           :file file
           :test (parser/top-level-name loc)})))))

(def ^:private eager-builders
  "Lazy core functions a `vec` makes eager, with the function that builds the vector at once and the argument counts it takes.

  `(map f)` and `(filter p)` are transducers, with no collection to build from, and
  `filterv` takes one collection where `mapv` takes any number."
  {"map" ["mapv" #(>= % 2)]
   "filter" ["filterv" #{2}]})

(defn- child-loc
  "Return the loc of node among the children of loc."
  [loc node]
  (->> loc z/down parser/right-siblings
       (filter #(identical? node (z/node %)))
       first))

(defn- eager-call
  "Describe loc when it calls core's `map` or `filter` with a collection, counting unwritten arguments a thread passes, or nil.

  A comment or `#_` in the call would be lost by the rewrite, and a reader conditional
  among its arguments may read as nothing on one platform and leave a transducer."
  [loc ns-info unwritten]
  (when (= :list (some-> loc z/tag))
    (let [inner-name (some-> loc z/down parser/sym-name)
          [fused-name arity?] (get eager-builders inner-name)
          arguments (rest (code-children (z/node loc)))]
      (when (and fused-name
                 (arity? (+ unwritten (count arguments)))
                 (not-any? written-reader-conditional? arguments)
                 (core-name-unshadowed? loc ns-info fused-name))
        (when-let [inner-head (core-call-head loc ns-info inner-name)]
          {:fused-name fused-name
           :heads [[inner-head inner-name] [(describe-name fused-name loc ns-info) fused-name]]
           :arguments (map n/string arguments)})))))

(defn- thread-ending-in-eager-call
  "Describe loc when it is a `->>` whose last step calls core's `map` or `filter` with the thread's collection, or nil.

  A comment or `#_` in the thread would be lost by the rewrite, and a reader conditional
  may leave the thread without its starting value on one platform."
  [loc ns-info]
  (when-let [thread-head (core-call-head loc ns-info "->>")]
    (let [children (code-children (z/node loc))]
      (when (and (>= (count children) 3)
                 (not-any? written-reader-conditional? children))
        (some-> (eager-call (child-loc loc (last children)) ns-info 1)
                (update :heads conj [thread-head "->>"])
                (assoc :wrapped-thread? true))))))

(defn- vec-of-eager-call
  "Describe loc when it is a `vec` of a `map` or `filter` call, or of a `->>` ending in one, or nil.

  A comment or `#_` beside the `map`, `filter` or `->>` would be lost by the rewrite, and a
  step of a thread takes an argument it does not show."
  [loc ns-info]
  (when-let [head (core-call-head loc ns-info "vec")]
    (let [[inner & more] (rest (code-children (z/node loc)))]
      (when (and (empty? more)
                 (not (threaded-step? loc)))
        (let [inner-loc (child-loc loc inner)]
          (some-> (or (eager-call inner-loc ns-info 0)
                      (thread-ending-in-eager-call inner-loc ns-info))
                  (update :heads conj [head "vec"])))))))

(defn- vec-of-map-filter-candidate
  "Record a `vec` of a `map` or `filter` call, or of a `->>` ending in one, or nil."
  [loc ns-info file]
  (when-let [call (vec-of-eager-call loc ns-info)]
    (assoc call
           :type ::vec-of-map-filter
           :fn-literal? (= :fn (z/tag loc))
           :form-text (z/string loc)
           :position (parser/position loc)
           :file file
           :test (parser/top-level-name loc))))

(defn- threaded-vec-of-map-filter-candidate
  "Record a `->>` whose last two steps are a `map` or `filter` call and `vec`, or nil.

  A comment or `#_` in the thread would be lost by the rewrite, and a thread that is a
  step of another takes an argument it does not show, which may land after the `vec`."
  [loc ns-info file]
  (when-let [thread-head (core-call-head loc ns-info "->>")]
    (let [children (code-children (z/node loc))
          [step vec-node] (take-last 2 children)]
      (when (and (>= (count children) 4)
                 (not (threaded-step? loc)))
        (when-let [call (eager-call (child-loc loc step) ns-info 1)]
          (when (core-name-unshadowed? loc ns-info "vec")
            (assoc (update call :heads conj
                           [thread-head "->>"]
                           [(describe-head (child-loc loc vec-node) ns-info) "vec"])
                   :type ::vec-of-map-filter
                   :step-text (n/string step)
                   :form-text (z/string loc)
                   :position (parser/position loc)
                   :file file
                   :test (parser/top-level-name loc))))))))

(defn- binding-children [loc]
  (parser/written-child-locs (heads/unwrap-meta loc)))

(defn- binding-site-name [loc]
  (let [value (some-> loc heads/unwrap-meta z/node heads/token-value)]
    (when (or (symbol? value) (keyword? value)) (name value))))

(defn- binding-sites
  "Return binding tokens. An `:or` key binds nothing, so it is never one."
  [loc]
  (let [loc (heads/unwrap-meta loc)]
    (case (some-> loc z/tag)
      :token (when (symbol? (heads/token-value (z/node loc))) [loc])
      :vector (->> loc
                   binding-children
                   (mapcat binding-sites))
      :namespaced-map (-> loc binding-children last binding-sites)
      :map (->> (partition-all 2 (binding-children loc))
                (mapcat (fn [[k v]]
                          (let [key (heads/token-value (z/node k))]
                            (cond
                              (= :as key) (binding-sites v)
                              (= :or key) nil
                              (and (keyword? key) (contains? #{"keys" "syms" "strs"} (name key)))
                              (->> v binding-children (map heads/unwrap-meta) (filter binding-site-name))
                              :else (binding-sites k))))))
      nil)))

(defn- paired-binding-sites [loc]
  (->> loc
       binding-children
       (partition-all 2)
       (mapcat (fn [[binding init]]
                 (if (= :let (heads/token-value (z/node binding)))
                   (paired-binding-sites init)
                   (->> binding
                        binding-sites
                        (map #(vector % init binding))))))))

(defn- binding-parameter-vectors
  "Return parameter vectors, stopping before any body vectors."
  [forms]
  (when-let [opening (some-> forms first heads/unwrap-meta)]
    (case (z/tag opening)
      :vector [opening]
      :list (keep #(when (= :list (z/tag (heads/unwrap-meta %)))
                     (let [params (some-> % binding-children first heads/unwrap-meta)]
                       (when (= :vector (some-> params z/tag)) params)))
                  forms)
      (when (or (contains? #{:map :multi-line} (z/tag opening))
                (string? (heads/token-value (z/node opening))))
        (recur (rest forms))))))

(def ^:private binding-form-heads
  (->> ["let" "loop" "binding" "when-let" "if-let"
        "when-some" "if-some" "when-first"
        "doseq" "for" "dotimes" "letfn" "fn" "defn"
        "defn-" "def" "defonce"]
       (map #(symbol "cljs.core" %))
       (into #{'reagent.core/with-let})))

(defn- conditional-binding-form?
  "True when a reader conditional occurs in the form's binding containers or function preamble."
  [loc head]
  (letfn [(conditional? [loc]
            (when loc
              (some parser/reader-conditional-kind
                    (tree-seq #(not= :uneval (z/tag %)) parser/written-child-locs loc))))
          (function? [forms]
            (when-let [opening (some-> forms first heads/unwrap-meta)]
              (case (z/tag opening)
                :vector (conditional? opening)
                :list (some #(if (= :list (z/tag (heads/unwrap-meta %)))
                               (conditional? (first (binding-children %)))
                               (conditional? %))
                            forms)
                (or (conditional? opening)
                    (when (or (= :map (z/tag opening))
                              (= :multi-line (z/tag opening))
                              (let [value (heads/token-value (z/node opening))]
                                (or (symbol? value) (string? value))))
                      (recur (rest forms)))))))]
    (let [args (rest (binding-children loc))]
      (case (name head)
        ("fn" "defn" "defn-") (function? args)
        "letfn" (let [container (some-> args first heads/unwrap-meta)]
                  (or (parser/reader-conditional-kind container)
                      (some #(or (parser/reader-conditional-kind (heads/unwrap-meta %))
                                 (function? (binding-children %)))
                            (binding-children container))))
        (some-> args first conditional?)))))

(defn- form-binding-sites [loc head]
  (let [[_ & args] (binding-children loc)
        params (fn [forms] (for [vector (binding-parameter-vectors forms)
                                 site (binding-sites vector)]
                             [site nil]))
        name-site (when (symbol? (some-> args first heads/unwrap-meta z/node heads/token-value))
                    (first args))]
    (case (name head)
      ("def" "defonce") (when (seq args) [[(first args) (last args) (first args)]])
      ("fn" "defn" "defn-") (concat (when name-site [[name-site nil]])
                                    (params (if name-site (rest args) args)))
      "letfn" (->> args first binding-children
                   (mapcat (fn [f]
                             (let [[fn-name & arguments] (binding-children f)]
                               (cons [fn-name nil f] (params arguments))))))
      (paired-binding-sites (first args)))))

(def ^:private ref-initializers
  "Heads whose value is a ref object, read by their bare name."
  #{"use-ref" "useRef" "create-ref" "createRef"})

(defn- hiccup-props? [loc]
  (when (and (= :map (z/tag loc)) (= :vector (some-> loc z/up z/tag)))
    (let [[head props] (parser/written-child-locs (z/up loc))
          tag (some-> head z/node heads/token-value)]
      (and (or (keyword? tag) (symbol? tag))
           (identical? (z/node loc) (some-> props z/node))))))

(defn- ref-binding-names
  "Collect unambiguous local names used in evaluated Hiccup `:ref` props."
  [form ns-info]
  (letfn [(scan [loc ref?]
            (when-not (or (unevaluated? loc) (case-constant? loc))
              (let [value (when ref? (heads/token-value (z/node loc)))
                    text (when (and (symbol? value) (nil? (namespace value))) (name value))
                    head (when (contains? #{:list :fn} (z/tag loc))
                           (heads/resolve-head loc ns-info binding-form-heads))]
                (concat (when head
                          (map (fn [[site _]] [:binding (binding-site-name site)])
                               (form-binding-sites loc head)))
                        (when (and text (not (heads/bound-below? loc form text))) [[:ref text]])
                        (cond
                          (= :meta (z/tag loc)) (scan (heads/unwrap-meta loc) ref?)
                          (hiccup-props? loc)
                          (->> loc parser/written-child-locs (partition 2)
                               (mapcat (fn [[k v]]
                                         (concat (scan k ref?)
                                                 (scan v (or ref? (= :ref (heads/token-value (z/node k)))))))))
                          :else (->> loc
                                     parser/written-child-locs
                                     (mapcat #(scan % ref?))))))))]
    (let [uses (group-by first (scan form false))
          counts (->> uses :binding (map second) frequencies)]
      (->> (:ref uses)
           (map second)
           (filter #(= 1 (get counts %)))
           set))))

(defn- lift-binding-meta [loc]
  (if (= :meta (some-> loc z/up z/tag))
    (recur (z/up loc))
    loc))

(defn- destructured-key
  "Return the effective lookup key as source text for a keyed destructuring entry, or nil."
  [site]
  (let [entry (lift-binding-meta site)
        container (some-> entry z/up lift-binding-meta)
        marker-loc (some-> container z/left)
        marker (some-> marker-loc z/node heads/token-value)]
    (when (and (= :vector (some-> container heads/unwrap-meta z/tag))
               (= :map (some-> container z/up z/tag))
               (keyword? marker)
               (odd? (index-in-parent container)))
      (let [value (heads/token-value (z/node site))
            key-ns (or (namespace marker) (namespace value))
            key-name (name value)
            marker-text (z/string marker-loc)
            map-parent (some-> container z/up z/up)
            qualifier (when (= :namespaced-map (some-> map-parent z/tag))
                        (some-> map-parent z/down z/string))
            auto-prefix (cond
                          (str/starts-with? marker-text "::")
                          (subs marker-text 0 (- (count marker-text) (count (name marker))))
                          (and (= marker-text ":keys") (some-> qualifier (str/starts-with? "::")))
                          (if (= "::" qualifier) "::" (str qualifier "/")))]
        (case (name marker)
          "keys" (if auto-prefix (str auto-prefix key-name) (str (keyword key-ns key-name)))
          "syms" (str "'" (symbol key-ns key-name))
          "strs" (pr-str (str value))
          nil)))))

(defn- suffixed-name [plain suffix]
  (str (cond-> plain (str/ends-with? plain "?") (subs 0 (dec (count plain)))) "-" suffix))

(defn- bang-binding-hint
  "Suggest a name and a merge priority: clash, ref, then plain."
  [text taken? ref? key]
  (let [plain (subs text 1)
        suggested (if ref? (suffixed-name plain "ref") plain)
        clash? (taken? suggested)
        base (if clash?
               (str "`" suggested "` is already bound; pick another name.")
               (str "Name it `" suggested "`" (if ref? ": it holds a ref." ".")))]
    {:hint (str base (when key (str " It also renames the key `" key "`; rename it where the map is built.")))
     ::hint-priority (cond clash? 2 ref? 1 :else 0)}))

(defn- binding-form [[site init binding]]
  (let [site (heads/unwrap-meta site)]
    (parser/normalize-form
     (if (= :list (some-> binding z/tag))
       ;; Keep the small letfn declaration so equal names and parameters with different bodies stay apart.
       (->> binding binding-children (map z/string) (str/join " "))
       (str (z/string site)
            (when (and init (= site (some-> binding heads/unwrap-meta)))
              (str " " (z/string init))))))))

(defn- binding-form-views [loc head]
  (if (conditional-binding-form? loc head)
    (map #(z/replace loc (z/node (% (z/of-node (z/node loc)))))
         [parser/clj-view parser/cljs-view])
    [loc]))

(defn legacy-binding-forms
  "Return distinct short forms for `binding-name` in a legacy whole-form baseline entry.

  Read only the binding sites of the recorded form, because nested binding forms had their own entries."
  [source binding-name]
  (let [loc (z/of-string source)
        head (symbol (parser/sym-name (z/down loc)))]
    (->> (binding-form-views loc head)
         (mapcat #(form-binding-sites % head))
         (filter #(= (name binding-name) (binding-site-name (first %))))
         (group-by #(parser/position (first %)))
         vals
         (map first)
         (map binding-form)
         set)))

(defn- form-symbol-names [form]
  (into #{}
        (keep (fn [node]
                (let [value (heads/token-value node)]
                  (when (symbol? value) (name value)))))
        (tree-seq n/inner? n/children (z/node form))))

(defn- bang-binding-finding [form file names symbols refs [site init :as binding]]
  (let [site (heads/unwrap-meta site)
        text (binding-site-name site)]
    (when (and text (str/starts-with? text "!") (> (count text) 1))
      (let [symbols @symbols
            taken? #(or (contains? symbols %) (contains? names %) (heads/locally-bound? site %))
            init-head (when (= :list (some-> init z/tag)) (some-> init z/down parser/sym-name))
            ref? (or (contains? ref-initializers init-head)
                     (and (not (heads/locally-bound? form text)) (contains? @refs text)))
            [row col] (parser/position site)]
        (cond-> (merge {:type :bang-prefixed-binding
                        :kw (symbol text)
                        :form (parser/normalize-form (z/string form))
                        :binding-form (binding-form binding)
                        :file file
                        :row row
                        :col col}
                       (bang-binding-hint text taken? ref? (destructured-key site)))
          (parser/top-level-name form) (assoc :test (parser/top-level-name form)))))))

(defn- merge-binding-hints [findings]
  ;; Hint priority can change with body edits. Keep the first platform's binding
  ;; identity (clj before cljs) even when another platform supplies the hint.
  (-> (apply max-key ::hint-priority findings)
      (dissoc ::hint-priority)
      (assoc :binding-form (:binding-form (first findings)))))

(defn- bang-binding-findings [loc ns-info file]
  (when-let [head (when (and (contains? #{:list :fn} (z/tag loc))
                             (= :token (some-> loc z/down z/tag))
                             (not (case-constant? loc)))
                    (heads/resolve-head loc ns-info binding-form-heads))]
    (let [forms (binding-form-views loc head)
          findings (mapcat (fn [form]
                             (let [sites (vec (form-binding-sites form head))
                                   names (->> sites
                                              (map (comp binding-site-name first))
                                              set)
                                   refs (delay (ref-binding-names form ns-info))
                                   symbols (delay (form-symbol-names loc))]
                               (keep #(bang-binding-finding loc file names symbols refs %) sites)))
                           forms)]
      (->> findings
           (group-by (juxt :row :col :kw))
           vals
           (map merge-binding-hints)
           (sort-by (juxt :row :col))))))

(defn- thread-nesting [direction initial steps]
  (let [fragments (mapv (fn [[head & arguments]]
                          (let [args (when (seq arguments) (str/join " " arguments))]
                            (if (= :first direction)
                              [(str "(" head " ") (str (when args (str " " args)) ")")]
                              [(str "(" head " " (when args (str args " "))) ")"])))
                        steps)]
    (apply str (concat (map first (rseq fragments)) [initial] (map second fragments)))))

(defn- written-step-parts [step]
  (if (= :list (z/tag step))
    (->> step
         parser/written-child-locs
         (mapv z/string))
    [(z/string step)]))

(defn- unsafe-thread-context? [loc]
  (:unsafe? (node-summary loc)))

(def ^:private context-functions
  (into core-fns (keep (fn [[sym v]]
                         (when (and (fn? @v) (not (:macro (meta v)))) (name sym))))
        (ns-publics 'clojure.core)))

(defn- function-body-role [{:keys [children params-index]} index]
  (let [params params-index]
    (if params
      (when (> index params) :eval)
      (when (and (pos? index) (= :list (n/tag (nth children index)))) :arity))))

(defn- evaluated-child-role [parent role index ns-info]
  (let [{:keys [children]
         :as summary} (node-summary parent)
        tag (z/tag parent)]
    (case role
      :bindings (when (odd? index) :eval)
      :letfn (when (= :list (n/tag (nth children index))) :arity)
      :arity (function-body-role summary index)
      :eval
      (case tag
        (:forms :vector) :eval
        :map (when (odd? index) :eval)
        (:list :fn)
        (let [at (z/down parent)
              head (certain-head at ns-info)
              core? (and (= :core (:library head))
                         (or (= :core (:kind head)) (:certain-core? head)))
              name (:name head)]
          (when (pos? index)
            (cond
              (and core? (contains? context-functions name)) :eval
              core?
              (case name
                ("let" "loop" "when-let" "if-let" "when-some" "if-some")
                (if (= index 1) :bindings :eval)
                "letfn" (if (= index 1) :letfn :eval)
                ("if" "if-not" "when" "when-not" "do" "cond" "and" "or" "try") :eval
                "case" (when (or (and (>= index 3) (odd? index))
                                 (and (= index (dec (count children))) (even? index))) :eval)
                ("fn" "defn" "defn-") (function-body-role summary index)
                ("def" "defonce") (when (and (>= index 2) (= index (dec (count children)))) :eval)
                ("doseq" "for") (when (>= index 2) :eval)
                "catch" (when (>= index 3) :eval)
                "finally" :eval
                nil)
              (and (= :var (:kind head))
                   (contains? #{:clojure.test/testing} (:var head))) :eval)))
        nil)
      nil)))

(defn- evaluated-context [loc ns-info]
  (let [^java.util.IdentityHashMap cache @(parser/file-state ::evaluated-context (java.util.IdentityHashMap.))]
    (letfn [(context [current]
              (let [node (z/node current)]
                (if (.containsKey cache node)
                  (.get cache node)
                  (let [parent (z/up current)
                        inherited (when parent (context parent))
                        role (if parent
                               (when-not (and (not= :forms (z/tag parent)) (unsafe-thread-context? parent))
                                 (evaluated-child-role parent (:role inherited) (:index (node-summary current)) ns-info))
                               :eval)
                        head (when (and parent (= :eval (:role inherited))
                                        (contains? #{:list :fn} (z/tag parent)))
                               (certain-head (z/down parent) ns-info))
                        result {:role role
                                :core-vars (into (:core-vars inherited #{})
                                                 (when (= :core (:library head)) (:namespace-vars head)))}]
                    (.put cache node result)
                    result))))]
      (context loc))))

(defn- evaluated-context? [loc ns-info]
  (= :eval (:role (evaluated-context loc ns-info))))

(defn- enclosing-levels [loc ns-info higher-order-weight]
  (loop [current loc found []]
    (let [parent (when-not (= :fn (z/tag current)) (z/up current))
          slot (when (and parent (or (link-shaped? parent) (= :fn (z/tag parent))))
                 (data-slot parent ns-info higher-order-weight))]
      (if (and slot (identical? (z/node current) (z/node (second slot))))
        (recur parent (conj found (level parent ns-info higher-order-weight slot)))
        (vec (reverse found))))))

(defn- written-thread-level [direction step ns-info higher-order-weight]
  (let [list? (= :list (z/tag step))
        at (if list? (z/down step) step)]
    (when (= :token (some-> at z/tag))
      (let [head (certain-head at ns-info)
            arity (inc (if list? (-> step parser/written-child-locs rest count) 0))
            [slot arity?] (function-data-slot (:library head) (:name head) higher-order-weight)]
        (when (or (= arity 1) (and (= slot direction) (arity? arity)))
          {:head head
           :bonus-head (bonus-head at ns-info higher-order-weight head)
           :head-name (parser/sym-name at)
           :direction (if (= arity 1) :either direction)
           :arity arity})))))

(defn- short-thread-candidate [higher-order-weight loc ns-info file]
  (let [at (z/down loc)
        written (when (= :token (some-> at z/tag)) (parser/raw at))]
    (when (contains? #{"->" "->>" "clojure.core/->" "clojure.core/->>" "cljs.core/->" "cljs.core/->>"} written)
      (let [head (certain-head at ns-info)
            [initial & steps] (call-arguments loc)
            direction (if (= "->" (:name head)) :first :last)]
        (when (and (not (:arrows-unsafe? (file-tokens loc)))
                   (or (= :core (:kind head)) (:certain-core? head)) (= :core (:library head))
                   (= (:name head) (name (symbol written)))
                   initial (seq steps)
                   (not-any? #(and (= :token (z/tag %))
                                   (contains? higher-order-fns (parser/sym-name %))) steps)
                   (not (and (= :list (z/tag initial)) (nil? (z/down initial))))
                   (not (unsafe-thread-context? loc))
                   (evaluated-context? loc ns-info)
                   (not (heads/method-definition? loc))
                   (not (member-position? loc))
                   (not (case-constant? loc)))
          (let [levels (mapv #(written-thread-level direction % ns-info higher-order-weight) steps)
                initial-call? (= :list (z/tag initial))
                initial-head (when initial-call? (certain-head (z/down initial) ns-info))
                initial-levels (when initial-call? (chain-levels initial ns-info higher-order-weight))]
            (when (every? some? levels)
              {:type ::short-thread
               :context-vars (:core-vars (evaluated-context loc ns-info))
               :levels (into (into (enclosing-levels loc ns-info higher-order-weight) (reverse levels)) initial-levels)
               :file file
               :test (parser/top-level-name loc)
               :head head
               :call-heads (cond-> (mapv :head levels)
                             initial-call? (conj initial-head))
               :form-text (z/string loc)
               :position (parser/position loc)
               :nesting {:direction direction
                         :initial (z/string initial)
                         :steps (mapv written-step-parts steps)
                         :fn-literal? (= :fn (z/tag loc))}})))))))

(defn- handle [min-calls higher-order-weight loc ns-info file]
  (when-not (unevaluated? loc)
    (let [higher-order-weight (if (and (> higher-order-weight 1) (:arrows-unsafe? (file-tokens loc)))
                                1
                                higher-order-weight)
          found (concat
                 (when (= :list (z/tag loc)) (definition loc ns-info file))
                 (when (= :list (z/tag loc))
                   (when-let [defined (short-thread-definition loc ns-info)] [defined]))
                 (keep identity [(chain-candidate min-calls higher-order-weight loc ns-info file)
                                 (short-thread-candidate higher-order-weight loc ns-info file)
                                 (else-nil-candidate loc ns-info file)
                                 (negated-test-candidate loc ns-info file)
                                 (into-empty-candidate loc ns-info file)
                                 (plus-minus-one-candidate loc ns-info file)
                                 (true-clause-candidate loc ns-info file)
                                 (negated-equality-candidate loc ns-info file)
                                 (vec-of-map-filter-candidate loc ns-info file)
                                 (threaded-vec-of-map-filter-candidate loc ns-info file)])
                 (bang-binding-findings loc ns-info file))]
      (when (seq found)
        {:decls (vec found)
         :usages []
         :dynamics []}))))

(defn- settle-head
  "Settle what a head names now that every definition in the project is known."
  [{:keys [kind var vars name alternatives]
    :as head} definitions]
  (if alternatives
    (let [resolved (map #(settle-head % definitions) alternatives)]
      (if (apply = resolved) (first resolved) {:kind :other}))
    (case kind
      :local (if-let [defined (seq (keep definitions vars))]
               {:kind (if (and (apply = vars) (every? #{:fn} defined)) :project :other)}
               {:kind :core
                :library :core
                :name name})
      :var {:kind (if (= :fn (get definitions var)) :project :other)}
      head)))

(defn- step?
  "True when a level is a step the scan can vouch for.

  A one-argument call needs a head known to be a function. A call of more is a step only
  for a head whose data slot is known, core or `clojure.string` by name, or a method call.
  A `vec` the vec-of-map-filter rule asks to write as `mapv` or `filterv` is no step, so the
  chain below it is threaded without it, and a thread ending in that `vec` is never asked for."
  [{:keys [direction arity]
    :as level} definitions higher-order-weight]
  (let [{:keys [kind library name method?]} (settle-head (:head level) definitions)]
    (cond
      (some-> (:vec-of-eager-call level) (vec-of-map-filter? definitions)) false
      (= :either direction)
      (case kind
        (:keyword :host :project) true
        :core (contains? (if (= :string library) string-fns core-fns) name)
        false)
      :else
      (case kind
        :core (let [[slot arity?] (function-data-slot library name higher-order-weight)]
                (boolean (and slot (arity? arity))))
        :host (boolean (and method? (= :first direction)))
        false))))

(defn- split-steps
  "Split steps, innermost first, where they stop agreeing on which slot they thread into.

  A one-argument step threads either way. Read from the innermost step up, it joins the part
  below it, unless `toward-last?` and the part below threads into the first slot: then it
  waits for the part above, and joins it if that part threads into the last slot."
  [steps toward-last?]
  (loop [steps steps
         current []
         direction nil
         pending []
         done []]
    (if-let [{step-direction :direction
              :as step} (first steps)]
      (cond
        (and toward-last? (= :either step-direction) (= :first direction))
        (recur (rest steps) current direction (conj pending step) done)

        (or (= :either step-direction) (nil? direction) (= direction step-direction))
        (recur (rest steps)
               (into current (conj pending step))
               (if (= :either step-direction) direction step-direction)
               []
               done)

        (= :last step-direction)
        (recur (rest steps) (conj pending step) :last [] (conj done current))

        :else
        (recur (rest steps) [step] step-direction [] (conj done current)))
      (conj done (into current pending)))))

(defn- split-by-direction
  "Split run where its steps stop agreeing on which slot they thread into, each way a one-argument step can go.

  A one-argument step between a `->>` part and a `->` part reads best as one more step of the
  sequence pipeline, so the parts where it joins the `->>` part come first, marked
  `:preferred`: `(mapv f (range (count (get-in db path))))` keeps
  `(->> (get-in db path) count range (mapv f))` whole. The parts where it joins the part
  below follow, for [[longest-run]] to fall back on when they make a longer run:
  `(contains? (set (map :id xs)) id)` keeps `(->> xs (map :id) set)` whole either way."
  [run]
  (let [parts (fn [toward-last?]
                (->> (split-steps (reverse run) toward-last?)
                     (map (comp vec reverse))
                     reverse))]
    (concat (map #(with-meta % {:preferred true}) (parts true))
            (parts false))))

(defn- runs
  "Split levels into the maximal runs whose every level is a step, threading one way."
  [levels definitions higher-order-weight]
  (->> levels
       (partition-by #(step? % definitions higher-order-weight))
       (filter #(step? (first %) definitions higher-order-weight))
       (mapcat split-by-direction)))

(defn- drop-wrappers [run]
  (drop-while #(wrapper? (:head-name %)) run))

(defn- keep-literal-call
  "Leave a call on a literal as the thread's starting value rather than a step of it.

  `(:question (:params (request-to \"/qa\")))` threads to `(-> (request-to \"/qa\") :params
  :question)`: a path or a constant reads backwards at the head of a thread. A collection is
  a sequence pipeline's natural start, so a `->>` step on one stays a step:
  `(->> [3 1 2] (map inc) sort vec)`."
  [run]
  (let [innermost (last run)]
    (if (and (:literal-argument? innermost) (not= :last (:direction innermost)))
      (butlast run)
      run)))

(def ^:private text-max 40)

(defn- misquoted-on-one-line?
  "True when collapsing text to one line would change a part of it no whitespace sits in.

  A comment runs to the end of its line, a string or regex keeps its spaces and line
  breaks, and the space after a `\\(` character is no space after a bracket, so collapsing
  any of them would show something the source does not say."
  [text]
  (->> (p/parse-string-all text)
       (tree-seq n/inner? n/children)
       (some #(and (not (n/inner? %))
                   (not (n/whitespace? %))
                   (or (not= (n/string %) (parser/normalize-form (n/string %)))
                       (re-find #"[(\[{]$" (n/string %)))))
       boolean))

(defn- shown
  "Return text as a rewrite shows it: whole, or, given a limit, `...` once longer or spanning lines."
  [text limit]
  (if (and limit (or (> (count text) limit) (str/includes? text "\n")))
    "..."
    text))

(defn- shown-on-one-line
  "Return text as an identity shows it: collapsed to one line, then whole or `...` once longer than `text-max`.

  A value a formatter wraps across lines then keeps the identity it had on one. Text one
  line would misquote shows as `...`."
  [text]
  (let [line (parser/normalize-form text)]
    (if (or (misquoted-on-one-line? text) (> (count line) text-max))
      "..."
      line)))

(defn- operator [run]
  (if (some #(= :last (:direction %)) run) "->>" "->"))

(defn- rewrite
  "Spell out the thread for run, every part whole or, given a limit, shortened."
  [run limit]
  (let [step (fn [{:keys [head-text other-arguments]}]
               (if (seq other-arguments)
                 (str "(" head-text " " (->> other-arguments
                                             (map #(shown % limit))
                                             (str/join " ")) ")")
                 head-text))
        steps (->> run reverse (map step) (str/join " "))
        thread (str (operator run) " " (shown (:argument-text (last run)) limit) " " steps)]
    (if (:fn-literal? (first run))
      (str "#(" thread ")")
      (str "(" thread ")"))))

(defn- finding [{:keys [file test]} run]
  (let [[row col] (:position (first run))]
    (cond-> {:kw (symbol (operator run))
             :type :nested-call-chain
             :form (-> run first :form-text parser/normalize-form)
             :file file
             :row row
             :col col
             :rewrite (rewrite run nil)
             :hint (str "Thread it: " (rewrite run text-max))}
      test (assoc :test test))))

(defn- function-definitions
  "Map each var the project defines to :fn, or to :other when any definition of it is not a fn.

  The same var can be defined twice, in a `.cljs` and a `.clj` file read together, and
  only one that is a function in both counts."
  [declarations]
  (->> declarations
       (filter #(= ::definition (:type %)))
       (group-by :var)
       (map (fn [[var defined]]
              [var (if (every? #(= :fn (:kind %)) defined) :fn :other)]))
       (into {})))

(defn- call-count [run definitions higher-order-weight]
  (->> run
       (map (fn [{:keys [bonus-head]}]
              (let [{:keys [kind library name]} (settle-head bonus-head definitions)]
                (if (and (= :core kind) (= :core library) (contains? higher-order-fns name)
                         (not-any? definitions (:namespace-vars bonus-head)))
                  higher-order-weight
                  1))))
       (reduce +' 0)))

(defn- longest-run
  "Return the longest run of a chain that is long enough to report, or nil.

  Threading two runs of one chain would nest one thread inside the other, so a chain is
  reported once, as its longest run. A `:preferred` run wins a tie, and among the rest the
  innermost does."
  [min-calls definitions higher-order-weight runs]
  (->> runs
       (map (fn [run]
              (let [kept (keep-literal-call (drop-wrappers run))]
                [(call-count kept definitions higher-order-weight) (if (:preferred (meta run)) 1 0) kept])))
       (filter #(>= (first %) min-calls))
       (reduce (fn [best ranked] (if (>= (compare (pop ranked) (pop best)) 0) ranked best)) [0 0 nil])
       peek))

(defn- core-named?
  "True when head, settled against the project's definitions, is core's core-name."
  [head definitions core-name]
  (= {:kind :core
      :library :core
      :name core-name}
     (select-keys (settle-head head definitions) [:kind :library :name])))

(defn- else-nil-form
  "Spell out a cond by its first clause and its else clause, counting the clauses between.

  This is the finding's identity in a baseline, so it leaves out what churns: the clauses
  between, and a first value too long to show."
  [{:keys [head-text fn-literal? first-clause clauses-between else-text]}]
  (let [[first-test first-value] first-clause]
    (str (if fn-literal? "#(" "(") head-text " " first-test " " (shown-on-one-line first-value)
         (when (pos? clauses-between) (str " ..." clauses-between " more..."))
         " " else-text " nil)")))

(defn- else-nil-finding [{:keys [else-text position file test]
                          :as candidate}]
  (let [[row col] position]
    (cond-> {:kw 'cond
             :type :cond-else-nil
             :form (parser/normalize-form (else-nil-form candidate))
             :file file
             :row row
             :col col
             :hint (str "Drop the " else-text " nil clause: a cond no clause matches returns nil")}
      test (assoc :test test))))

(defn- negated-test-form
  "Spell out an `if` or `when` by its test and its first two branches, counting the rest.

  This is the finding's identity in a baseline, so a branch too long to show is left out."
  [{:keys [head-text fn-literal? test-text body]}]
  (let [shown-body (->> body
                        (take 2)
                        (map shown-on-one-line))
        more (- (count body) 2)]
    (str (if fn-literal? "#(" "(") head-text " " test-text
         (apply str (map #(str " " %) shown-body))
         (when (pos? more) (str " ..." more " more..."))
         ")")))

(defn- negated-test-finding [{:keys [form-name folded-name negated-text position file test]
                              :as candidate}]
  (let [[row col] position]
    (cond-> {:kw (symbol form-name)
             :type :negated-test
             :form (parser/normalize-form (negated-test-form candidate))
             :file file
             :row row
             :col col
             :hint (str "Write (" folded-name " " (shown negated-text text-max) " ...)")}
      test (assoc :test test))))

(defn- negated-equality? [{:keys [head equality-head not-equal-head]} definitions]
  (and (core-named? head definitions "not")
       (core-named? equality-head definitions "=")
       (core-named? not-equal-head definitions "not=")))

(defn- negated-test? [{:keys [equality form-name folded-name head not-head folded-head]} definitions]
  (and (not (some-> equality (negated-equality? definitions)))
       (core-named? head definitions form-name)
       (core-named? not-head definitions "not")
       (core-named? folded-head definitions folded-name)))

(defn- into-empty? [{:keys [builder head builder-head source-head]} definitions]
  (and (core-named? head definitions "into")
       (core-named? builder-head definitions builder)
       (or (nil? source-head) (core-named? source-head definitions (:name source-head)))))

(defn- into-empty-hint
  "Spell out the call the finding asks for: `mapv` or `filterv` in place of a `vec` of a `map` or `filter`, `vec` or `set` otherwise."
  [{:keys [builder eager-call source-text]} definitions]
  (if (some-> eager-call (vec-of-map-filter? definitions))
    (vec-of-map-filter-hint eager-call)
    (str "Write (" builder " " (shown source-text text-max) ")")))

(defn- into-empty-finding [definitions {:keys [fn-literal? head-text target-text source-text position file test]
                                        :as candidate}]
  (let [[row col] position]
    (cond-> {:kw 'into
             :type :into-empty
             :form (parser/normalize-form (str (if fn-literal? "#(" "(") head-text " " target-text " "
                                               source-text ")"))
             :file file
             :row row
             :col col
             :hint (into-empty-hint candidate definitions)}
      test (assoc :test test))))

(defn- vec-of-map-filter? [{:keys [heads]} definitions]
  (every? (fn [[head core-name]] (core-named? head definitions core-name)) heads))

(defn- vec-of-map-filter-hint
  "Spell out the call the finding asks for, and in a thread the steps it takes the place of."
  [{:keys [fused-name fn-literal? arguments step-text wrapped-thread?]}]
  (let [call (str fused-name (apply str (map #(str " " (shown % text-max)) arguments)))]
    (cond
      step-text (str "Write (" call ") in place of " (shown step-text text-max) " vec")
      wrapped-thread? (str "Write " (if fn-literal? "#(" "(") "->> ... (" call "))")
      :else (str "Write " (if fn-literal? "#(" "(") call ")"))))

(defn- vec-of-map-filter-finding [{:keys [form-text position file test]
                                   :as candidate}]
  (let [[row col] position]
    (cond-> {:kw 'vec
             :type :vec-of-map-filter
             :form (parser/normalize-form form-text)
             :file file
             :row row
             :col col
             :hint (vec-of-map-filter-hint candidate)}
      test (assoc :test test))))

(defn- plus-minus-one? [{:keys [head-name step-name head step-head]} definitions]
  (and (core-named? head definitions head-name)
       (core-named? step-head definitions step-name)))

(defn- plus-minus-one-hint
  "Spell out the step the finding asks for: the bare function for `#(+ % 1)`, a call otherwise.

  Only in ClojureScript: in Clojure, `*unchecked-math*` turns `(+ % 1)` into an add that
  wraps on overflow, and the call `(inc %)` with it, where `inc` passed as a value checks."
  [{:keys [step-name fn-literal? operand-text file]}]
  (cond
    (and fn-literal?
         (contains? #{"%" "%1"} operand-text)
         (str/ends-with? file ".cljs")) (str "Write " step-name)
    fn-literal? (str "Write #(" step-name " " (shown operand-text text-max) ")")
    :else (str "Write (" step-name " " (shown operand-text text-max) ")")))

(defn- plus-minus-one-finding [{:keys [head-name fn-literal? head-text operand-text position file test]
                                :as candidate}]
  (let [[row col] position]
    (cond-> {:kw (symbol head-name)
             :type :plus-minus-one
             :form (parser/normalize-form (str (if fn-literal? "#(" "(") head-text " " operand-text " 1)"))
             :file file
             :row row
             :col col
             :hint (plus-minus-one-hint candidate)}
      test (assoc :test test))))

(defn- negated-equality-finding [{:keys [fn-literal? head-text equality-text arguments position file test]}]
  (let [[row col] position
        call (str "not= " (->> arguments
                               (map #(shown % text-max))
                               (str/join " ")))]
    (cond-> {:kw 'not
             :type :negated-equality
             :form (parser/normalize-form (str (if fn-literal? "#(" "(") head-text " " equality-text ")"))
             :file file
             :row row
             :col col
             :hint (str "Write " (if fn-literal? "#(" "(") call ")")}
      test (assoc :test test))))

(defn- true-clause? [{:keys [form-name thread-name head thread-head]} definitions]
  (and (core-named? head definitions form-name)
       (core-named? thread-head definitions thread-name)))

(defn- true-clause-form
  "Spell out a conditional thread by its expression and its first `true` clause, counting the others.

  This is the finding's identity in a baseline, so it counts the other clauses rather than
  show them, and leaves out an expression or step too long to show."
  [{:keys [head-text fn-literal? expression-text steps before after]}]
  (str (if fn-literal? "#(" "(") head-text " " (shown-on-one-line expression-text)
       (when (pos? before) (str " ..." before " before..."))
       " true " (shown-on-one-line (first steps))
       (when (pos? after) (str " ..." after " more..."))
       ")"))

(defn- true-clause-hint
  "Spell out where the steps tested true go: into the expression when they lead, around the thread otherwise.

  A step after a conditional one runs after it, so moving it into the expression would
  change the order."
  [{:keys [form-name thread-name steps leading?]}]
  (let [[step & more] steps
        text (shown step text-max)
        named (if (= "..." text) "the step tested true" text)]
    (cond
      (and (seq more) leading?) (str "Thread the " (count steps) " steps tested true with " thread-name
                                     ": they always run")
      (seq more) (str "Thread the " form-name " into the " (count steps) " steps tested true with " thread-name
                      ", keeping their order: they always run")
      leading? (str "Thread " named " with " thread-name ": its test is true, so it always runs")
      :else (str "Thread the " form-name " into " named " with " thread-name
                 ": its test is true, so it always runs after the clauses above it"))))

(defn- true-clause-finding [{:keys [form-name position file test]
                             :as candidate}]
  (let [[row col] position]
    (cond-> {:kw (symbol form-name)
             :type :unconditional-cond-threading
             :form (parser/normalize-form (true-clause-form candidate))
             :file file
             :row row
             :col col
             :hint (true-clause-hint candidate)}
      test (assoc :test test))))

(defn- known-thread-function? [head definitions]
  (let [{:keys [kind library name]} (settle-head head definitions)]
    (or (contains? #{:keyword :project} kind)
        (and (= :core kind)
             (or (contains? (if (= :string library) string-fns core-fns) name)
                 (contains? data-slots [library name])
                 (and (= :core library) (contains? higher-order-fns name)))))))

(defn- short-thread-definitions [declarations]
  (->> declarations
       (filter #(= ::short-thread-definition (:type %)))
       (mapcat :vars)
       (reduce (fn [index var]
                 (update index (namespace var) (fnil conj #{}) (name var)))
               {})))

(defn- project-defined? [namespace-definitions vars]
  (some #(contains? (get namespace-definitions (namespace %)) (name %)) vars))

(defn- short-thread-finding [min-calls higher-order-weight definitions namespace-definitions candidate]
  (let [{:keys [head call-heads levels position form-text nesting file test]} candidate]
    (when (and (core-named? head definitions (:name head))
               (not (project-defined? namespace-definitions (:namespace-vars head)))
               (not (project-defined? namespace-definitions (:context-vars candidate)))
               (every? #(known-thread-function? % definitions) call-heads)
               (not (longest-run min-calls definitions higher-order-weight (runs levels definitions higher-order-weight))))
      (let [[row col] position
            nested (str (when (:fn-literal? nesting) "#")
                        (thread-nesting (:direction nesting) (:initial nesting) (:steps nesting)))]
        (cond-> {:kw (symbol (:name head))
                 :type :short-thread
                 :form (parser/normalize-form form-text)
                 :file file
                 :row row
                 :col col
                 :rewrite nested
                 :hint (str "Nest it: " nested)}
          test (assoc :test test))))))

(defn- analyze* [min-calls higher-order-weight {:keys [declarations declarations-in-run]}]
  (let [evidence (or declarations-in-run declarations)
        definitions (function-definitions evidence)
        namespace-definitions (delay (short-thread-definitions evidence))]
    {:nested-call-chain
     (->> declarations
          (filter #(= ::chain (:type %)))
          (keep (fn [candidate]
                  (when-let [run (longest-run min-calls definitions higher-order-weight
                                              (runs (:levels candidate) definitions higher-order-weight))]
                    (when (or (nil? (:output-arrows-safe? candidate))
                              (and (get (:output-arrows-safe? candidate) (operator run))
                                   (not-any? definitions (get (:output-arrow-vars candidate) (operator run)))))
                      (finding candidate run)))))
          vec)
     :short-thread
     (->> declarations
          (filter #(= ::short-thread (:type %)))
          (keep #(short-thread-finding min-calls higher-order-weight definitions @namespace-definitions %))
          vec)
     :cond-else-nil
     (->> declarations
          (filter #(and (= ::else-nil (:type %)) (core-named? (:head %) definitions "cond")))
          (mapv else-nil-finding))
     :negated-test
     (->> declarations
          (filter #(and (= ::negated-test (:type %)) (negated-test? % definitions)))
          (mapv negated-test-finding))
     :into-empty
     (->> declarations
          (filter #(and (= ::into-empty (:type %)) (into-empty? %
                                                                definitions)))
          (mapv #(into-empty-finding definitions %)))
     :plus-minus-one
     (->> declarations
          (filter #(and (= ::plus-minus-one (:type %)) (plus-minus-one? % definitions)))
          (mapv plus-minus-one-finding))
     :negated-equality
     (->> declarations
          (filter #(and (= ::negated-equality (:type %)) (negated-equality? %
                                                                            definitions)))
          (mapv negated-equality-finding))
     :unconditional-cond-threading
     (->> declarations
          (filter #(and (= ::true-clause (:type %)) (true-clause? % definitions)))
          (mapv true-clause-finding))
     :bang-prefixed-binding (filterv #(= :bang-prefixed-binding (:type %)) declarations)
     :vec-of-map-filter
     (->> declarations
          (filter #(and (= ::vec-of-map-filter (:type %)) (vec-of-map-filter? %
                                                                              definitions)))
          (mapv vec-of-map-filter-finding))}))

(defn- suggestion [min-calls]
  (str min-calls " or more calls nested one inside another, each passing its result to the "
       "next, so they read from the inside out. Rewrite them as the -> or ->> thread the "
       "finding spells out, which reads top to bottom in the order the calls run."))

(def ^:private else-nil-suggestion
  (str "A cond ends in :else nil, or another keyword or true paired with nil. A cond no clause "
       "matches returns nil already, so the clause only looks like a chosen default. Drop it."))

(def ^:private negated-test-suggestion
  (str "An if or when tests (not x). Write (if-not x a b) or (when-not x ...), which carry the "
       "negation in their name."))

(def ^:private into-empty-suggestion
  (str "(into [] xs) or (into #{} xs) pours a collection into an empty vector or set. Write "
       "(vec xs) or (set xs), which name the collection they build."))

(def ^:private vec-of-map-filter-suggestion
  (str "(vec (map f xs)) or (vec (filter p xs)) builds a lazy seq only to pour it into a vector. Write "
       "(mapv f xs) or (filterv p xs), which build the vector at once."))

(def ^:private plus-minus-one-suggestion
  (str "(+ x 1) or (- x 1) adds or subtracts a literal 1. Write (inc x) or (dec x), which name "
       "the step. The finding shows when an anonymous function can become bare inc or dec."))

(def ^:private negated-equality-suggestion
  "(not (= a b)) negates an equality. Write (not= a b), which says it in one name.")

(def ^:private unconditional-cond-threading-suggestion
  (str "A cond-> or cond->> clause tests true, so its step always runs. Thread it with -> or ->> "
       "and keep cond-> for the steps a test decides."))

(defrecord IdiomsGroup [min-calls higher-order-weight extensions]
  group/RuleGroup
  (group-id [_] :idioms)
  (group-name [_] "Idioms")
  (parse-handlers [_] {:handle-list (fn [loc ns-info file] (handle min-calls higher-order-weight loc ns-info file))})
  (analyze [_ data] (analyze* min-calls higher-order-weight data))
  (summary-lines [_ {:keys [nested-call-chain short-thread cond-else-nil negated-test into-empty plus-minus-one negated-equality
                            unconditional-cond-threading vec-of-map-filter bang-prefixed-binding]}]
    [["Nested call chain:" (count nested-call-chain)]
     ["Short thread:" (count short-thread)]
     ["Cond else nil:" (count cond-else-nil)]
     ["Negated test:" (count negated-test)]
     ["Into empty:" (count into-empty)]
     ["Plus or minus one:" (count plus-minus-one)]
     ["Negated equality:" (count negated-equality)]
     ["Unconditional cond threading:" (count unconditional-cond-threading)]
     ["Vec of map or filter:" (count vec-of-map-filter)]
     ["Bang-prefixed binding:" (count bang-prefixed-binding)]])
  (failed? [_ _] false)
  (suggestions [_] {:nested-call-chain (suggestion min-calls)
                    :short-thread (str "A thread below the nested-call-chain threshold reads more simply nested. "
                                       "Use the nested form in the hint.")
                    :cond-else-nil else-nil-suggestion
                    :negated-test negated-test-suggestion
                    :into-empty into-empty-suggestion
                    :plus-minus-one plus-minus-one-suggestion
                    :negated-equality negated-equality-suggestion
                    :unconditional-cond-threading unconditional-cond-threading-suggestion
                    :vec-of-map-filter vec-of-map-filter-suggestion
                    :bang-prefixed-binding "Name a binding without a leading !; dereferencing already shows it holds a reference."})
  (docs-anchors [_]
    {:cond-else-nil "cond-else-nil"
     :into-empty "into-empty"
     :negated-equality "negated-equality"
     :negated-test "negated-test"
     :nested-call-chain "nested-call-chain"
     :short-thread "short-thread"
     :plus-minus-one "plus-or-minus-one"
     :unconditional-cond-threading "unconditional-cond-threading"
     :vec-of-map-filter "vec-of-map-or-filter"
     :bang-prefixed-binding "bang-prefixed-binding"})
  (rule->tier [_] {:nested-call-chain :cleanup
                   :short-thread :cleanup
                   :cond-else-nil :cleanup
                   :negated-test :cleanup
                   :into-empty :cleanup
                   :plus-minus-one :cleanup
                   :negated-equality :cleanup
                   :unconditional-cond-threading :cleanup
                   :vec-of-map-filter :cleanup
                   :bang-prefixed-binding :cleanup})
  (default-levels [_]
    {:nested-call-chain :warning
     :short-thread :warning
     :cond-else-nil :warning
     :negated-test :warning
     :into-empty :warning
     :plus-minus-one :warning
     :negated-equality :warning
     :unconditional-cond-threading :warning
     :vec-of-map-filter :warning
     :bang-prefixed-binding :warning})
  (platforms [_] #{:clj :cljs})
  (file-extensions [_] extensions))

(defn make-group
  "Return an idioms RuleGroup configured with the given map.

  Supported keys:
    :min-calls 3 — the shortest chain reported, counted after a wrapper and a call on a
      literal are set aside.
    :higher-order-weight 1 — the weight of a resolved higher-order core call.

  `clj?` is the experimental `.clj` mode."
  ([] (make-group nil false))
  ([config] (make-group config false))
  ([config clj?]
   (let [min-calls (when (map? config) (:min-calls config))
         weight (when (map? config) (:higher-order-weight config))]
     (->IdiomsGroup (if (and (int? min-calls) (>= min-calls 2)) min-calls 3)
                    (if (and (int? weight) (pos? weight)) weight 1)
                    (group/extensions-for clj?)))))

(def group (make-group))
