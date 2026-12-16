(ns cljs-patrol.groups.style-values
  (:require
   [cljs-patrol.group :as group]
   [cljs-patrol.heads :as heads]
   [cljs-patrol.hiccup :as hiccup]
   [cljs-patrol.parser :as parser]
   [clojure.string :as str]
   [rewrite-clj.zip :as z]))

(def ^:private declarations
  #{'spade.core/defclass 'spade.core/defattrs 'spade.core/defglobal 'spade.core/defkeyframes})

(def ^:private branches
  #{'cljs.core/if 'cljs.core/if-not 'cljs.core/when 'cljs.core/when-not 'cljs.core/case 'cljs.core/cond})

(def ^:private style-calls
  (into branches #{'cljs.core/merge 'cljs.core/assoc 'cljs.core/-> 'cljs.core/cond-> 'cljs.core/list
                   'reagent.core/merge-props}))

(def ^:private at-rules
  "Garden's conditional at-rules. Spade accepts them without a require, and then they resolve as core names."
  (set (for [namespace-name ["garden.stylesheet" "cljs.core"]
             rule ["at-media" "at-supports" "at-container"]]
         (symbol namespace-name rule))))

(defn- literal [loc]
  (when (contains? #{:token :multi-line} (z/tag loc))
    (try (z/sexpr loc) (catch Exception _ nil))))

(defn- raw-text [text]
  (str/trim (str/replace text #"(?i)!important\s*$" "")))

(defn- checked-value [loc ns-info]
  (let [value (literal loc)]
    (cond
      (number? value) (raw-text (parser/raw loc))
      (string? value) (raw-text value)
      (keyword? value) (raw-text (name value))
      (qualified-symbol? value)
      (or (parser/resolve-full-symbol (str value) ns-info)
          (when (str/includes? (namespace value) ".") value)))))

(defn- called-core-name
  "Return the name of the core form that loc calls by that name, when it is one of candidates."
  [loc ns-info candidates bound?]
  (when (= :list (z/tag loc))
    (let [resolved (heads/resolve-head loc ns-info candidates bound?)]
      (when (and resolved (= (name resolved) (some-> loc z/down parser/sym-name)))
        (name resolved)))))

(defn- branch-results [branch args]
  (case branch
    ("if" "if-not") (drop 1 args)
    ("when" "when-not") (take-last 1 (rest args))
    "case" (let [clauses (rest args)]
             (concat (take-nth 2 (rest clauses))
                     (when (odd? (count clauses)) [(last clauses)])))
    "cond" (take-nth 2 (rest args))))

(defn- results [loc ns-info bound?]
  (if (= :list (z/tag loc))
    (if-let [branch (called-core-name loc ns-info branches bound?)]
      (mapcat #(results % ns-info bound?)
              (branch-results branch (rest (parser/written-child-locs loc))))
      (when (called-core-name loc ns-info '#{cljs.core/str} bound?) [loc]))
    [loc]))

(def ^:private first-placeholder
  "The first of the private-use characters that stand for a form in the text of a `str` call."
  0xE000)

(defn- placeholder-index
  "Return the index in forms that a character stands for, or nil for a character of the text, such as an icon-font glyph."
  [forms character]
  (let [index (- (int character) first-placeholder)]
    (when (< -1 index (count forms)) index)))

(defn- composed-value
  "Return the text a `str` call builds, each non-literal argument as one placeholder character, and what each stands for.

  A placeholder stands for a resolved symbol, or nil for a form that cannot be read."
  [loc ns-info]
  (->> loc
       parser/written-child-locs
       rest
       (reduce (fn [{:keys [forms]
                     :as composed} arg]
                 (let [value (literal arg)]
                   (if (or (string? value) (number? value))
                     (update composed :text str (if (string? value) value (parser/raw arg)))
                     (-> composed
                         (update :text str (char (+ first-placeholder (count forms))))
                         (update :forms conj (when (qualified-symbol? value) (checked-value arg ns-info)))))))
               {:text ""
                :forms []})))

(defn- read-value
  "Return the text to check, with the symbols its placeholders stand for, or nil for a value the rule leaves alone."
  [loc ns-info]
  (if (= :list (z/tag loc))
    (update (composed-value loc ns-info) :text raw-text)
    (when-some [checked (checked-value loc ns-info)]
      (if (symbol? checked)
        {:text (str (char first-placeholder))
         :forms [checked]}
        {:text checked
         :forms []}))))

(defn- parts-of
  "Split a value at the whitespace outside parentheses."
  [text]
  (loop [[character & remaining] text
         depth 0
         part ""
         parts []]
    (let [finished (cond-> parts (seq part) (conj part))]
      (cond
        (nil? character) finished
        (and (zero? depth) (Character/isWhitespace (char character))) (recur remaining depth "" finished)
        :else (recur remaining
                     (case character
                       \( (inc depth)
                       \) (max 0 (dec depth))
                       depth)
                     (str part character)
                     parts)))))

(defn- fallback
  "Return the fallback of a string that is one `var(--name, fallback)` call."
  [text]
  (some-> (re-matches #"(?is)var\(\s*--[^\s,()]+\s*,(.*)\)" text) second str/trim))

(defn- allowed?
  "True when a value is on the list, or each of its parts is.

  A `var(…)` part counts as its fallback. A part that joins text and a form that is not literal
  counts as allowed, since its text is not known."
  [allow {:keys [text forms]}]
  (letfn [(listed-part? [part]
            (let [index (when (= 1 (count part)) (placeholder-index forms (first part)))
                  inner (fallback part)]
              (cond
                (contains? allow part) true
                index (let [form (nth forms index)]
                        (or (nil? form) (contains? allow form)))
                inner (listed-text? inner)
                :else (boolean (some #(placeholder-index forms %) part)))))
          (listed-text? [value]
            (or (contains? allow value)
                (let [parts (parts-of value)]
                  (and (seq parts) (every? listed-part? parts)))))]
    (listed-text? text)))

(defn- property-name [loc]
  (let [value (literal loc)]
    (cond
      (keyword? value) (keyword (name value))
      (string? value) (keyword value))))

(defn- style-call? [loc ns-info bound?]
  (and (= :list (z/tag loc))
       (or (called-core-name loc ns-info style-calls bound?)
           (heads/resolve-head loc ns-info at-rules bound?))))

(defn- selector-head
  "Return the text of a selector vector's head, without the style maps, blocks and calls after it."
  [children ns-info bound?]
  (->> children
       (map-indexed vector)
       (take-while (fn [[index child]]
                     (not (or (contains? #{:map :vector :namespaced-map :meta} (z/tag child))
                              (and (pos? index) (style-call? child ns-info bound?))))))
       (map (comp parser/raw second))
       (str/join " ")))

(defn- style-name
  "Return the full name a symbol in a style position refers to, or nil for a local."
  [loc ns-info bound?]
  (let [value (literal loc)]
    (when (symbol? value)
      (if (namespace value)
        (checked-value loc ns-info)
        (when-not (or (bound? (name value)) (heads/locally-bound? loc (name value)))
          (or (parser/resolve-full-symbol (name value) ns-info)
              (symbol (:ns-name ns-info) (name value))))))))

(declare style-parts)

(defn- pairs [locs selector]
  (for [[key value] (partition 2 locs)]
    {:key key
     :value value
     :selector selector}))

(defn- step-parts
  "Read one step of a `->` or `cond->` over a style map."
  [step selector {:keys [ns-info bound?]
                  :as context}]
  (let [args (rest (parser/written-child-locs step))]
    (case (called-core-name step ns-info '#{cljs.core/assoc cljs.core/merge reagent.core/merge-props} bound?)
      "assoc" (pairs args selector)
      ("merge" "merge-props") (mapcat #(style-parts % selector context) args)
      nil)))

(defn- call-parts [loc selector {:keys [ns-info bound?]
                                 :as context}]
  (let [args (rest (parser/written-child-locs loc))
        read-all (partial mapcat #(style-parts % selector context))
        call (called-core-name loc ns-info style-calls bound?)]
    (case call
      nil (when (heads/resolve-head loc ns-info at-rules bound?)
            (read-all (rest args)))
      ("merge" "list" "merge-props") (read-all args)
      "assoc" (concat (read-all (take 1 args)) (pairs (rest args) selector))
      "->" (concat (read-all (take 1 args))
                   (mapcat #(step-parts % selector context) (rest args)))
      "cond->" (concat (read-all (take 1 args))
                       (mapcat #(step-parts % selector context) (take-nth 2 (drop 2 args))))
      (read-all (branch-results call args)))))

(defn- style-parts
  "Return what a form in a style position holds.

  That is `{:key :value :selector}` for each property, and `{:style full-name}` for each symbol
  that can name a shared style."
  [loc selector {:keys [ns-info bound?]
                 :as context}]
  (case (z/tag loc)
    :map (pairs (parser/written-child-locs loc) selector)
    :vector (let [children (parser/written-child-locs loc)
                  selector (conj selector (selector-head children ns-info bound?))
                  body (if (contains? #{:map :vector} (some-> children first z/tag)) children (rest children))]
              (mapcat #(style-parts % selector context) body))
    :list (call-parts loc selector context)
    :token (when-let [full-name (style-name loc ns-info bound?)]
             [{:style full-name}])
    nil))

(defn- written-text [loc]
  (str/replace (parser/raw loc) #"\s*\n\s*" " "))

(defn- findings [entries parts {:keys [ns-info bound? file top-level]}]
  (for [{:keys [key value selector]} parts
        :when key
        :let [property (property-name key)
              entry (get entries property)]
        :when entry
        result (results value ns-info bound?)
        :let [value (read-value result ns-info)]
        :when (and value (not (allowed? (:allow entry) value)))
        :let [[row col] (parser/position result)]]
    {:type :unlisted-style-value
     :kw property
     :top-level top-level
     :selector selector
     :value (written-text result)
     :form (written-text result)
     :file file
     :row row
     :col col
     :hint (:message entry)}))

(defn- style-uses [parts]
  (for [{:keys [style]} parts :when style]
    {:type ::style-use
     :style style}))

(defn- top-level-name [form]
  (some-> form parser/written-child-locs second heads/unwrap-meta parser/sym-name))

(defn- read-declaration [entries form ns-info file]
  (let [bound? (->> (heads/arities (some-> form z/down z/right))
                    (mapcat #(heads/binding-names (z/node (:params %))))
                    set)
        context {:ns-info ns-info
                 :bound? bound?
                 :file file
                 :top-level (top-level-name form)}
        parts (->> form
                   parser/written-child-locs
                   (drop 2)
                   (filter #(contains? #{:map :vector :list :token} (z/tag %)))
                   (mapcat #(style-parts % [] context)))]
    (concat (findings entries parts context)
            (style-uses parts))))

(defn- read-def
  "Return the values of a `def` as one held record, which counts only when a style uses the name."
  [entries form ns-info file]
  (let [context {:ns-info ns-info
                 :bound? #{}
                 :file file
                 :top-level (top-level-name form)}
        value (->> form parser/written-child-locs (drop 2) last)
        parts (when (contains? #{:map :vector :list :token} (some-> value z/tag))
                (style-parts value [] context))
        found (findings entries parts context)
        styles (keep :style parts)]
    (when (and (:top-level context) (or (seq found) (seq styles)))
      [{:type ::shared-style
        :style (symbol (:ns-name ns-info) (:top-level context))
        :findings (vec found)
        :styles (vec styles)}])))

(defn- handle-file [entries loc ns-info file]
  {:usages
   (->> (iterate z/right loc)
        (take-while some?)
        (filter #(= :list (z/tag %)))
        (mapcat (fn [form]
                  (cond
                    (heads/resolve-head form ns-info declarations) (read-declaration entries form ns-info file)
                    (heads/resolve-head form ns-info '#{cljs.core/def}) (read-def entries form ns-info file))))
        vec)})

(defn- component
  "Return the full name of a Hiccup vector's component, or nil for a tag, a local or an unknown head."
  [loc ns-info]
  (let [head (z/down loc)
        value (some-> head literal)]
    (when (and (symbol? value)
               (not (and (nil? (namespace value)) (heads/locally-bound? loc (name value)))))
      (or (parser/resolve-full-symbol (parser/raw head) ns-info)
          (when (some-> (namespace value) (str/includes? ".")) value)
          (when-not (namespace value) (symbol (:ns-name ns-info) (name value)))))))

(defn- checks-component? [{:keys [components]} full-name]
  (and full-name
       (or (= :all components)
           (contains? components full-name)
           (contains? components (symbol (namespace full-name) "*")))))

(defn- enclosing-top-level [loc]
  (->> (iterate z/up loc)
       (take-while #(and % (not= :forms (z/tag %))))
       last
       top-level-name))

(defn- prop-parts
  "Return the parts of a Hiccup vector's props, when they are a map or a call that the rule follows."
  [loc selector context]
  (let [props (second (parser/written-child-locs loc))]
    (when (contains? #{:map :list} (some-> props z/tag))
      (filter :key (style-parts props selector context)))))

(defn- nested-style-parts
  "Return the style parts in the `:style` prop and in the props that an entry names in `:nested-props`.

  A nested props map can hold a `:style` prop of its own."
  [parts {:keys [nested-props]} context]
  (mapcat (fn [{:keys [key value selector]}]
            (let [prop (property-name key)
                  inside (conj selector (parser/raw key))]
              (when (contains? #{:map :list :token} (z/tag value))
                (cond
                  (= :style prop) (style-parts value inside context)
                  (contains? nested-props prop)
                  (let [nested (filter :key (style-parts value inside context))]
                    (concat nested (nested-style-parts nested {:nested-props nested-props} context)))))))
          parts))

(defn- handle-vector [entries loc ns-info file]
  (let [head (some-> loc z/down)
        component-name (when head (component loc ns-info))]
    (when (or component-name
              (and head (hiccup/html-tag? (hiccup/parse-tag (parser/raw head)))))
      (let [context {:ns-info ns-info
                     :bound? #{}
                     :file file
                     :top-level (enclosing-top-level loc)}
            parts (prop-parts loc [(parser/raw head)] context)]
        (when (seq parts)
          (let [named (for [[property entry] entries
                            :when (and (set? (:components entry)) (checks-component? entry component-name))
                            found (findings {property entry} parts context)]
                        found)
                hiccup-parts (for [[property entry] entries
                                   part (concat (when (and (= :all (:components entry)) component-name) parts)
                                                (nested-style-parts parts entry context))]
                               (assoc part :entry {property entry}))
                hiccup-found (concat (mapcat #(findings (:entry %) [%] context) hiccup-parts)
                                     (->> hiccup-parts (map #(select-keys % [:style])) distinct style-uses))]
            {:usages
             (vec (concat (when (and (seq named) (not (contains? (hiccup/enclosing-forms loc) :unrendered)))
                            named)
                          (when (and (seq hiccup-found)
                                     (not (hiccup/inside-non-hiccup-form? loc))
                                     (not (hiccup/re-frame-vector? loc ns-info)))
                            hiccup-found)))}))))))

(defn- used-shared-styles
  "Return the shared styles that a style uses, directly or through another shared style."
  [usages]
  (let [shared (group-by :style (filter #(= ::shared-style (:type %)) usages))]
    (loop [pending (map :style (filter #(= ::style-use (:type %)) usages))
           seen #{}]
      (if-let [style (first pending)]
        (if (contains? seen style)
          (recur (rest pending) seen)
          (recur (concat (mapcat :styles (get shared style)) (rest pending)) (conj seen style)))
        (mapcat shared seen)))))

(defn- unlisted-values [usages]
  (->> (concat (filter #(= :unlisted-style-value (:type %)) usages)
               (mapcat :findings (used-shared-styles usages)))
       (sort-by (juxt :file :row :col))
       vec))

(defrecord StyleValuesGroup [entries]
  group/RuleGroup
  (group-id [_] :style-values)
  (group-name [_] "Style values")
  (parse-handlers [_] (if (seq entries)
                        {:handle-file (partial handle-file entries)
                         :handle-vector (partial handle-vector entries)}
                        {}))
  (analyze [_ {:keys [usages]}]
    {:unlisted-style-value (unlisted-values usages)})
  (summary-lines [_ result]
    (when (seq entries) [["Unlisted style values:" (count (:unlisted-style-value result))]]))
  (failed? [_ _] false)
  (suggestions [_] {:unlisted-style-value "Use a value from the property's allow list."})
  (docs-anchors [_] {:unlisted-style-value "unlisted-style-value"})
  (rule->tier [_] {:unlisted-style-value :cleanup})
  (default-levels [_] {:unlisted-style-value :warning})
  (platforms [_] #{:cljs})
  (file-extensions [_] group/cljs-extensions))

(defn- invalid-config [message value]
  (throw (ex-info (str ":style-values " message ", got " (binding [*print-namespace-maps* false] (pr-str value)))
                  {:style-values value})))

(defn- read-entry [entry]
  (when-not (map? entry)
    (invalid-config "entry must be a map" entry))
  (when-let [unknown (->> entry keys (remove #{:properties :allow :components :nested-props :message}) seq)]
    (invalid-config (str "entry has unknown keys " (str/join ", " unknown)) entry))
  (let [{:keys [properties allow components nested-props message]} entry]
    (when-not (and (set? properties) (seq properties) (every? simple-keyword? properties))
      (invalid-config ":properties must be a non-empty set of keywords without a namespace" entry))
    (when-not (and (set? allow) (every? #(or (number? %) (string? %) (qualified-symbol? %)) allow))
      (invalid-config ":allow must be a set of numbers, strings and symbols with a namespace" entry))
    (when-not (or (not (contains? entry :components))
                  (= :all components)
                  (and (set? components) (seq components) (every? qualified-symbol? components)))
      (invalid-config ":components must be :all or a non-empty set of symbols with a namespace" entry))
    (when-not (or (not (contains? entry :nested-props))
                  (and (set? nested-props) (seq nested-props) (every? simple-keyword? nested-props)))
      (invalid-config ":nested-props must be a non-empty set of keywords without a namespace" entry))
    (when-not (and (string? message) (not (str/blank? message)))
      (invalid-config ":message must be a non-blank string" entry))
    (assoc entry :allow (into #{} (map #(if (symbol? %) % (raw-text (if (number? %) (pr-str %) %)))) allow))))

(defn make-group
  ([] (make-group []))
  ([config]
   (when-not (vector? config)
     (invalid-config "must be a vector of entries" config))
   (let [entries (mapv read-entry config)
         properties (mapcat :properties entries)]
     (when-let [repeated (seq (for [[property n] (frequencies properties) :when (< 1 n)] property))]
       (invalid-config (str "names " (str/join ", " repeated) " in more than one entry") config))
     (->StyleValuesGroup (into {} (for [entry entries property (:properties entry)] [property entry]))))))
