(ns cljs-patrol.groups.spade
  "Spade rule group: detects unused CSS-in-CLJS style declarations."
  (:require
   [cljs-patrol.group :as group]
   [cljs-patrol.groups.spade.selectors :as selectors]
   [cljs-patrol.heads :as heads]
   [cljs-patrol.hiccup :as hiccup]
   [cljs-patrol.parser :as parser]
   [cljs-patrol.style-blocks :as blocks]
   [clojure.string :as str]
   [rewrite-clj.node :as n]
   [rewrite-clj.zip :as z]))

(defn- pseudo-selector-key? [kw-str]
  (str/starts-with? kw-str ":&"))

(defn- pseudo-findings
  "A `:&`-prefixed key belongs to a selector, not to a style map, wherever the map sits.
  Nested blocks carry the same defect as the base map, so every one of them is read."
  [list-loc style-kw file]
  (for [{:keys [map-loc selector]} (blocks/style-maps list-loc)
        key-loc (blocks/map-key-locs map-loc)
        :when (parser/kw-node? key-loc)
        :let [pseudo (parser/raw key-loc)]
        :when (pseudo-selector-key? pseudo)]
    {:kw style-kw
     :type :pseudo-in-main-map
     :selector pseudo
     :block selector
     :form (str style-kw " " (if (str/blank? selector) pseudo (str selector " " pseudo)))
     :file file
     :row (parser/position-row key-loc)}))

(defn- leading-self-selectors [vector-loc]
  (loop [loc (z/down vector-loc)
         acc []]
    (if (and loc
             (parser/kw-node? loc)
             (pseudo-selector-key? (parser/raw loc)))
      (recur (z/right loc) (conj acc (parser/raw loc)))
      acc)))

(defn- parent-selector [list-loc block]
  (let [parent (z/up block)]
    (when-not (identical? (z/node parent) (z/node list-loc))
      parent)))

(defn- at-rule-call?
  "True for a Garden at-rule call such as `(at-media {…} …)` or `(at-supports {…} …)`."
  [loc]
  (and (= :list (z/tag loc))
       (some-> loc z/down parser/sym-name (str/starts-with? "at-"))))

(defn- selector-tokens-label
  "The keyword, string and symbol selectors of a vector, without child forms or blocks."
  [vector-loc]
  (->> vector-loc
       blocks/selector-head
       (filter #(= :token (z/tag %)))
       (map parser/raw)
       (str/join " ")))

(defn- without-comments [node]
  (if (n/inner? node)
    (n/replace-children node (->> (n/children node)
                                  (remove #(= :comment (n/tag %)))
                                  (map without-comments)))
    node))

(defn- form-label
  "A form's source on one line, without comments or layout."
  [loc]
  (-> loc z/node without-comments n/string parser/normalize-form))

(defn- ancestor-label
  "A selector vector's own selectors, or an at-rule's name and its first argument."
  [loc]
  (if (= :vector (z/tag loc))
    (selector-tokens-label loc)
    (let [[head query] (parser/written-child-locs loc)]
      (str/join " " (cond-> [(parser/raw head)] query (conj (form-label query)))))))

(defn- binding-vector?
  "True for the binding vector of `let`, `for` and the like, which holds names and values, not selectors."
  [loc]
  (let [site (cond-> loc (= :meta (some-> loc z/up z/tag)) z/up)
        parent (z/up site)]
    (or (and (= :list (some-> parent z/tag))
             (contains? heads/let-like-heads (some-> parent z/down parser/sym-name))
             (identical? (z/node site) (some-> parent parser/written-child-locs second z/node)))
        (= ":let" (some-> site z/left parser/raw)))))

(defn- parent-selector-path [list-loc block]
  (->> (iterate #(parent-selector list-loc %) block)
       rest
       (take-while some?)
       (filter #(or (= :vector (z/tag %)) (at-rule-call? %)))
       reverse
       (map ancestor-label)
       (str/join " ")))

(defn- consecutive-self-selector-findings
  "Garden reads [:a :b {…}] as a descendant selector at every depth, not only at the top."
  [list-loc style-kw file]
  (for [block (blocks/selector-blocks list-loc)
        :let [selectors (leading-self-selectors block)
              parent (some-> (parent-selector list-loc block) blocks/selector-label)]
        :when (>= (count selectors) 2)]
    {:kw style-kw
     :type :consecutive-self-selectors
     :selectors selectors
     :block (or parent "")
     :form (str style-kw " " (when parent (str parent " ")) "[" (str/join " " selectors) "]")
     :file file
     :row (parser/position-row block)}))

(defn- class-only-map?
  "True if `value-loc` is the value of `:class` in a map with no other keys."
  [value-loc]
  (let [left (z/left value-loc)
        parent (z/up value-loc)]
    (and left
         (= :token (z/tag left))
         (= ":class" (parser/raw left))
         parent
         (= :map (z/tag parent))
         (= 2 (count (heads/code-forms (z/node parent)))))))

(def ^:private whole-reading-heads
  "Core functions that read every argument as a collection."
  #{'cljs.core/into 'cljs.core/merge})

(def ^:private target-reading-heads
  "Core functions that read their first argument as a map, and take the others as keys or values."
  #{'cljs.core/assoc 'cljs.core/assoc-in 'cljs.core/conj 'cljs.core/dissoc 'cljs.core/get 'cljs.core/get-in
    'cljs.core/update})

(def ^:private thread-first-heads
  "Forms that pass each step a value before the arguments the step writes."
  #{"->" "cond->" "some->"})

(def ^:private class-map-merging-heads
  "Functions that merge a `{:class …}` map with other props, so the map is not the whole props map."
  #{'reagent.core/merge-props})

(def ^:private map-reading-names
  "The names of the heads that can read a call as a map, whatever namespace they resolve to."
  (into #{"->"} (map name) (concat whole-reading-heads target-reading-heads)))

(defn- may-read-as-map?
  "True when list `loc` has a keyword head or a head named like one that reads a map. A cheap test before resolving."
  [loc]
  (let [head (z/down loc)]
    (or (parser/kw-node? head)
        (contains? map-reading-names (parser/sym-name head)))))

(defn- argument-index
  "Count the forms before `loc` in its list, the head and the `#_` forms excluded."
  [loc]
  (->> (parser/written-child-locs (z/up loc))
       (take-while #(not (identical? (z/node %) (z/node loc))))
       count
       dec))

(defn- next-written-sibling [loc]
  (->> loc parser/right-siblings (remove #(= :uneval (z/tag %))) first))

(defn- inside-discard? [loc]
  (some #(= :uneval (z/tag %)) (take-while some? (iterate z/up loc))))

(defn- inactive-declaration?
  "True when ClojureScript never runs a declaration.

  That is under `#_`, inside a `(comment …)` form, quoted or syntax-quoted, or in a reader-conditional branch
  ClojureScript does not read."
  [loc]
  (boolean (or (some #(or (contains? #{:quote :syntax-quote :uneval} (z/tag %))
                          (and (= :list (z/tag %))
                               (contains? #{"comment" "quote"} (some-> % z/down parser/sym-name))))
                     (take-while some? (rest (iterate z/up loc))))
               (not (parser/active-branch? #{":cljs"} loc)))))

(def ^:private default-text-elements
  #{"p" "span" "div" "h1" "h2" "h3" "h4" "h5" "h6" "label" "a" "strong" "em"})

(defn- leading-element [head]
  (let [selector (if (parser/kw-node? head)
                   (subs (parser/raw head) 1)
                   (selectors/string-value head))]
    (when selector
      (some-> (re-find #"^\p{L}[^:.#\[\s>+~,]*" selector) str/lower-case))))

(defn- nested-text-element-findings [list-loc style-kw file]
  (for [block (blocks/selector-blocks list-loc)
        :when (not (binding-vector? block))
        :let [elements (->> block
                            blocks/selector-head
                            (remove #(= :uneval (z/tag %)))
                            (keep leading-element)
                            distinct
                            vec)]
        :when (and (seq elements) (not (inactive-declaration? block)))
        :let [selector (selector-tokens-label block)
              parent (parent-selector-path list-loc block)]]
    {:kw style-kw
     :type :nested-text-element
     :elements elements
     :selector selector
     :block parent
     :form (str style-kw " " (when (seq parent) (str parent " ")) "[" selector "]")
     :file file
     :row (parser/position-row block)}))

(defn- threaded-step?
  "True when list `loc` is a step of a thread-first form, so its own first argument is the second one."
  [loc]
  (let [site (heads/site loc)
        head (heads/parent-head site)
        index (argument-index site)]
    (and (contains? thread-first-heads head)
         (pos? index)
         (or (not= "cond->" head) (even? index)))))

(defn- splice-reader-macro
  "Find the `#?@` whose branch is the vector at `loc`, or nil."
  [loc]
  (let [branch (some-> loc z/up)
        reader-macro (some-> branch z/up)]
    (when (and (= :vector (some-> loc z/tag))
               (= :list (some-> branch z/tag))
               (= :reader-macro (some-> reader-macro z/tag))
               (= "?@" (some-> reader-macro z/down parser/raw)))
      reader-macro)))

(defn- written-parent
  "Find the form that `site` is written in, past any `#?@` splices, and whether a splice was crossed."
  [site]
  (loop [loc site
         spliced? false]
    (let [parent (z/up loc)]
      (if-let [reader-macro (splice-reader-macro parent)]
        (recur (heads/site reader-macro) true)
        [parent spliced?]))))

(defn- spliced-into-thread?
  "True when list `loc` is spliced by a `#?@` into a thread-first form, where its argument positions cannot be read."
  [loc]
  (let [[outer spliced?] (written-parent loc)]
    (and spliced?
         (= :list (some-> outer z/tag))
         (contains? thread-first-heads (parser/sym-name (z/down outer))))))

(defn- reads-argument-as-map?
  "True when list `loc` reads its argument at `index` as a map, not as one value it passes on."
  [loc index ns-info]
  (let [head (z/down loc)]
    (if (parser/kw-node? head)
      (zero? index)
      (let [resolved (heads/resolve-head loc ns-info (into whole-reading-heads target-reading-heads))]
        (or (contains? whole-reading-heads resolved)
            (and (some? resolved) (zero? index)))))))

(defn- step-reads-as-map?
  "True when `step`, a step of a `->`, reads the threaded value as a map: a keyword, or a call that does."
  [step ns-info]
  (or (parser/kw-node? step)
      (and (= :list (z/tag step))
           (reads-argument-as-map? step 0 ns-info))))

(defn- read-as-data?
  "True when the call at `loc` hands its result to a form that reads it as a map.

  That form is a core function changing or merging it, a key lookup on it, or a `->` whose step
  after the call is one of these. A call passed to any other function is passed on whole, and is left alone."
  [loc ns-info]
  (let [site (heads/site loc)
        [parent spliced?] (written-parent site)]
    (and (contains? #{:list :fn} (some-> parent z/tag))
         (may-read-as-map? parent)
         (let [head-name (parser/sym-name (z/down parent))]
           (or (and (contains? #{"merge" "into"} head-name)
                    (contains? whole-reading-heads (heads/resolve-head parent ns-info whole-reading-heads)))
               (and (not spliced?)
                    (not (spliced-into-thread? (heads/site parent)))
                    (let [index (cond-> (argument-index site) (threaded-step? parent) inc)]
                      (or (and (zero? index) (reads-argument-as-map? parent index ns-info))
                          (and (= "->" head-name)
                               (some? (heads/resolve-head parent ns-info #{'cljs.core/->}))
                               (step-reads-as-map? (next-written-sibling site) ns-info))))))))))

(defn- merged-class-map?
  "True when the `{:class …}` map at `loc` is an argument of a function that merges it with other props."
  [loc ns-info]
  (let [parent (z/up (heads/site loc))]
    (and (= :list (some-> parent z/tag))
         (= "merge-props" (parser/sym-name (z/down parent)))
         (contains? class-map-merging-heads (heads/resolve-head parent ns-info class-map-merging-heads)))))

(defn- declared-style-names
  "Collect the names of the styles that the file of `loc` declares, once per file."
  [loc]
  (let [state (parser/file-state ::declared-style-names nil)]
    (or @state
        (let [root (last (take-while some? (iterate z/up loc)))
              lists-in (fn [top-level]
                         (if (= :reader-macro (z/tag top-level))
                           (->> (iterate z/next (z/subzip top-level))
                                (take-while (complement z/end?))
                                (filter #(= :list (z/tag %))))
                           [top-level]))
              names (->> (parser/written-child-locs root)
                         (mapcat lists-in)
                         (filter #(and (= :list (z/tag %))
                                       (contains? blocks/style-decl-fns (parser/sym-name (z/down %)))))
                         (keep #(some-> (parser/declared-name-loc %) parser/sym-name))
                         set)]
          (reset! state names)))))

(defn- resolve-style-call
  "Resolve the head of a call to the keyword of the style it may name, through the ns form's aliases or refers.

  A refer counts only for a name that the file does not declare as a style itself."
  [loc op-raw {:keys [ns-name]
               :as ns-info}]
  (if (contains? (declared-style-names loc) op-raw)
    (keyword ns-name op-raw)
    (when-let [resolved (or (parser/resolve-import-at (z/down loc) ns-info)
                            (when-not (str/includes? op-raw "/") (symbol ns-name op-raw)))]
      (keyword (namespace resolved) (name resolved)))))

(defn- tagged-map?
  "True when the map at `loc` is a tagged literal, such as a `#js` object.

  A tag reader reads the literal map, so a style call cannot take the map's place."
  [loc]
  (= :reader-macro (some-> loc heads/site z/up z/tag)))

(defn- class-only-map-call?
  "True when the call at `loc` is the only value of a `:class` map, and nothing changes or merges that map."
  [loc ns-info]
  (let [parent (z/up loc)
        class-map (cond
                    (class-only-map? loc) parent

                    (and parent
                         (= :vector (z/tag parent))
                         (= 1 (count (heads/code-forms (z/node parent))))
                         (class-only-map? parent))
                    (z/up parent))]
    (and class-map
         (not (tagged-map? class-map))
         (not (read-as-data? class-map ns-info))
         (not (merged-class-map? class-map ns-info)))))

(defn- props-slot?
  "True when the call at `loc` is the form right after the tag keyword of an element vector, where its props map goes.

  A vector that a re-frame call or effect takes is an event or a query, not an element."
  [loc ns-info]
  (let [vector-loc (z/up loc)]
    (and (= :vector (some-> vector-loc z/tag))
         (let [[head-loc props-loc] (parser/written-child-locs vector-loc)]
           (and props-loc
                (identical? (z/node props-loc) (z/node loc))
                (= :token (z/tag head-loc))
                (hiccup/html-tag? (hiccup/parse-tag (parser/raw head-loc)))))
         (not (hiccup/inside-non-hiccup-form? vector-loc))
         (not (hiccup/re-frame-vector? vector-loc ns-info)))))

(defn- class-value?
  "True when the call at `loc` is the value of `:class` in the props map of an element vector.

  A component may take a props map under `:class` on purpose, so its props map is left alone."
  [loc ns-info]
  (let [map-loc (z/up loc)]
    (and (= :map (some-> map-loc z/tag))
         (let [forms (vec (parser/written-child-locs map-loc))
               index (count (take-while #(not (identical? (z/node %) (z/node loc))) forms))]
           (and (odd? index)
                (< index (count forms))
                (= :token (z/tag (forms (dec index))))
                (= ":class" (parser/raw (forms (dec index))))))
         (props-slot? map-loc ns-info))))

(defn- call-slot
  "Return `:props` or `:class` when the call at `loc` sits in the props slot of an element or under `:class`, else nil.

  A call whose head names a local is not a style call, so it has no slot."
  [loc op-raw ns-info]
  (when-let [slot (cond
                    (props-slot? loc ns-info) :props
                    (class-value? loc ns-info) :class)]
    (when-not (heads/locally-bound? loc op-raw)
      slot)))

(defn- handle-list
  "Detect style declarations and usages from list nodes.
  Handles: defclass/defattrs declarations, and catch-all style function calls."
  [loc {:keys [ns-name]
        :as ns-info} file]
  (let [op-token (z/down loc)
        operator (parser/sym-name op-token)
        op-raw (when (and op-token (= :token (z/tag op-token))) (parser/raw op-token))
        row (parser/position-row loc)]
    (cond
      (contains? blocks/style-decl-fns operator)
      (let [name-loc (parser/declared-name-loc loc)]
        (when (and name-loc (= :token (z/tag name-loc)))
          (when-let [style-name (parser/sym-name name-loc)]
            (let [style-kw (keyword ns-name style-name)]
              {:decls (-> [(cond-> {:kw style-kw
                                    :type (keyword operator)
                                    :file file
                                    :row (parser/position-row name-loc)}
                             (inactive-declaration? loc) (assoc :inactive true))]
                          (into (pseudo-findings loc style-kw file))
                          (into (consecutive-self-selector-findings loc style-kw file))
                          (into (selectors/findings loc style-kw file))
                          (into (nested-text-element-findings loc style-kw file)))
               :usages []
               :dynamics []}))))

      operator
      (when-let [resolved (resolve-style-call loc op-raw ns-info)]
        (let [context (cond
                        (inside-discard? loc)
                        :discarded

                        (and (read-as-data? loc ns-info)
                             (not (heads/locally-bound? loc op-raw)))
                        :as-data

                        (class-only-map-call? loc ns-info)
                        :class-only-map)
              slot (when-not (= :discarded context) (call-slot loc op-raw ns-info))
              [_ col] (when slot (parser/position loc))]
          {:decls []
           :dynamics []
           :usages [(cond-> {:kw resolved
                             :type :style-call
                             :file file
                             :row row
                             :context context}
                      slot (assoc :slot slot
                                  :col col
                                  :form (parser/source-snippet (cond-> (z/up loc) (= :class slot) z/up))))]})))))

(defn- analyze* [text-elements {:keys [declarations declarations-in-run file-key usages usages-in-run reportable-file?]}]
  (let [style-decls (filter #(contains? #{:defclass :defattrs} (:type %)) declarations)
        run-style-decls (->> (or declarations-in-run declarations)
                             (filter #(contains? #{:defclass :defattrs} (:type %)))
                             (sort-by (juxt (comp (or file-key identity) :file) :row)))
        pseudo-in-main-map (filter #(= :pseudo-in-main-map (:type %)) declarations)
        consecutive-self-selectors (filter #(= :consecutive-self-selectors (:type %)) declarations)
        ampersand-not-at-start (filter #(= :spade-ampersand-not-at-start (:type %)) declarations)
        keyword-combinator (filter #(= :spade-keyword-combinator-selector (:type %)) declarations)
        style-calls (filter #(= :style-call (:type %)) (or usages-in-run usages))
        style-call-kws (set (map :kw style-calls))
        unused-styles (filter
                       (comp (or reportable-file? (constantly true)) :file)
                       (remove #(contains?
                                 style-call-kws (:kw %)) run-style-decls))
        usages-by-kw (group-by :kw style-calls)
        defattrs-as-data (for [decl style-decls
                               :when (= :defattrs (:type decl))
                               :when (some #(= :as-data (:context %))
                                           (get usages-by-kw (:kw decl)))]
                           decl)]
    {:unused-styles (filterv (set style-decls) (parser/distinct-by :kw unused-styles))
     :defattrs-as-data (vec defattrs-as-data)
     :nested-text-element (into []
                                (comp (filter #(= :nested-text-element (:type %)))
                                      (keep #(let [matched (filterv text-elements (:elements %))]
                                               (when (seq matched) (assoc % :elements matched)))))
                                declarations)
     :pseudo-in-main-map (vec pseudo-in-main-map)
     :consecutive-self-selectors (vec consecutive-self-selectors)
     :spade-ampersand-not-at-start (vec ampersand-not-at-start)
     :spade-keyword-combinator-selector (vec keyword-combinator)}))

(defn- summary-lines* [{:keys [unused-styles defattrs-as-data pseudo-in-main-map consecutive-self-selectors
                               spade-ampersand-not-at-start spade-keyword-combinator-selector nested-text-element]}]
  [["Unused styles:" (count unused-styles)]
   ["defattrs as data:" (count defattrs-as-data)]
   ["Pseudo-selector in main map:" (count pseudo-in-main-map)]
   ["Consecutive self-selectors:" (count consecutive-self-selectors)]
   ["Ampersand not at start:" (count spade-ampersand-not-at-start)]
   ["Keyword combinator selector:" (count spade-keyword-combinator-selector)]
   ["Nested text element:" (count nested-text-element)]])

(defn- failed?* [{:keys [unused-styles pseudo-in-main-map consecutive-self-selectors
                         spade-ampersand-not-at-start spade-keyword-combinator-selector]}]
  (boolean (or (seq unused-styles)
               (seq pseudo-in-main-map)
               (seq consecutive-self-selectors)
               (seq spade-ampersand-not-at-start)
               (seq spade-keyword-combinator-selector))))

(defrecord SpadeGroup [text-elements]
  group/RuleGroup
  (group-id [_] :spade)
  (group-name [_] "Spade")
  (parse-handlers [_] {:handle-list handle-list})
  (analyze [_ data] (analyze* text-elements data))
  (summary-lines [_ result] (summary-lines* result))
  (failed? [_ result] (failed?* result))
  (suggestions [_]
    {:unused-styles
     "Nothing calls this defclass or defattrs. Remove it, or call it where the style should apply."
     :defattrs-as-data
     (str "This defattrs is changed or read as a map, so the other attributes are hidden in it. Declare it with "
          "defclass and pass it as :class in a literal props map at every call. If no call needs props beside "
          ":class, pass the defattrs call whole instead.")
     :pseudo-in-main-map
     (str "Spade emits a pseudo-selector key inside a style map as an invalid CSS property and drops the rule. Move it into "
          "its own vector after the map, e.g. [:&:hover {...}].")
     :nested-text-element "Give the nested element its own class and apply that class directly to the element."
     :consecutive-self-selectors
     (str "Garden compiles [:&:before :&:after {...}] to a descendant selector, not a comma-joined one. "
          "Split it into sibling vectors [:&:before {...}] [:&:after {...}].")
     :spade-ampersand-not-at-start
     (str "Garden replaces & only at the start of a string selector; anywhere else it stays as literal text and the rule "
          "matches nothing. Move & to the front, or restructure the selector.")
     :spade-keyword-combinator-selector
     (str "Garden reads a keyword combinator like :> as its own selector in a comma list, not as a link to the next "
          "element. Use the string form, e.g. [\"> span\" {...}].")})
  (docs-anchors [_]
    {:consecutive-self-selectors "consecutive-self-selectors"
     :defattrs-as-data "defattrs-as-data"
     :nested-text-element "nested-text-element"
     :pseudo-in-main-map "pseudo-selector-in-spade-main-map"
     :spade-ampersand-not-at-start "ampersand-not-at-start"
     :spade-keyword-combinator-selector "keyword-combinator-selector"
     :unused-styles "unused-styles"})
  (rule->tier [_]
    {:unused-styles :cleanup
     :nested-text-element :cleanup
     :defattrs-as-data :deprecations
     :pseudo-in-main-map :bugs
     :consecutive-self-selectors :bugs
     :spade-ampersand-not-at-start :bugs
     :spade-keyword-combinator-selector :bugs})
  (default-levels [_]
    {:unused-styles :error
     :nested-text-element :off
     :defattrs-as-data :warning
     :pseudo-in-main-map :error
     :consecutive-self-selectors :error
     :spade-ampersand-not-at-start :error
     :spade-keyword-combinator-selector :error})
  (platforms [_] #{:cljs})
  (file-extensions [_] #{".cljs" ".cljc"}))

(defn make-group
  "Return a Spade RuleGroup configured with the given map.
  Supported keys:
    :nested-text-elements #{\"p\" …} — the elements `nested-text-element` reports when a
      selector starts with one. Replaces the default list."
  ([] (make-group nil))
  ([config]
   (let [elements (get config :nested-text-elements default-text-elements)]
     (when-not (and (set? elements) (every? string? elements))
       (throw (ex-info (str ":spade :nested-text-elements must be a set of strings, got " (pr-str elements))
                       {:value elements})))
     (->SpadeGroup (into #{} (map str/lower-case) elements)))))

(def group (make-group))
