(ns cljs-patrol.groups.style-values
  (:require
   [cljs-patrol.group :as group]
   [cljs-patrol.heads :as heads]
   [cljs-patrol.parser :as parser]
   [cljs-patrol.style-blocks :as style-blocks]
   [clojure.string :as str]
   [rewrite-clj.zip :as z]))

(def ^:private declarations
  #{'spade.core/defclass 'spade.core/defattrs 'spade.core/defglobal 'spade.core/defkeyframes})

(def ^:private branches
  #{'cljs.core/if 'cljs.core/if-not 'cljs.core/when 'cljs.core/when-not 'cljs.core/case 'cljs.core/cond})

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

(defn- results [loc ns-info bound?]
  (if (= :list (z/tag loc))
    (let [resolved (heads/resolve-head loc ns-info branches bound?)
          written (some-> loc z/down parser/sym-name)
          args (rest (parser/written-child-locs loc))]
      (when (and resolved (= written (name resolved)))
        (mapcat #(results % ns-info bound?)
                (case (name resolved)
                  ("if" "if-not") (drop 1 args)
                  ("when" "when-not") (take-last 1 (rest args))
                  "case" (let [clauses (rest args)]
                           (concat (take-nth 2 (rest clauses))
                                   (when (odd? (count clauses)) [(last clauses)])))
                  "cond" (take-nth 2 (rest args))))))
    [loc]))

(defn- property-name [loc]
  (let [value (literal loc)]
    (cond
      (keyword? value) (keyword (name value))
      (string? value) (keyword value))))

(defn- handle-file [entries loc ns-info file]
  {:usages
   (for [form (take-while some? (iterate z/right loc))
         :when (and (= :list (z/tag form)) (heads/resolve-head form ns-info declarations))
         :let [bound? (->> (heads/arities (some-> form z/down z/right))
                           (mapcat #(heads/binding-names (z/node (:params %))))
                           set)]
         {:keys [map-loc]} (style-blocks/style-maps form)
         [key value] (partition 2 (parser/written-child-locs map-loc))
         :let [property (property-name key)
               entry (get entries property)]
         :when entry
         result (results value ns-info bound?)
         :let [checked (checked-value result ns-info)]
         :when (and (some? checked) (not (contains? (:allow entry) checked)))
         :let [[row col] (parser/position result)]]
     {:type :unlisted-style-value
      :kw property
      :top-level (some-> form parser/written-child-locs second heads/unwrap-meta parser/sym-name)
      :selector (style-blocks/selector-path map-loc)
      :value (parser/raw result)
      :form (parser/raw result)
      :file file
      :row row
      :col col
      :hint (:message entry)})})

(defrecord StyleValuesGroup [entries]
  group/RuleGroup
  (group-id [_] :style-values)
  (group-name [_] "Style values")
  (parse-handlers [_] (if (seq entries) {:handle-file (partial handle-file entries)} {}))
  (analyze [_ {:keys [usages]}]
    {:unlisted-style-value (filterv #(= :unlisted-style-value (:type %)) usages)})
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
  (when-let [unknown (->> entry keys (remove #{:properties :allow :message}) seq)]
    (invalid-config (str "entry has unknown keys " (str/join ", " unknown)) entry))
  (let [{:keys [properties allow message]} entry]
    (when-not (and (set? properties) (seq properties) (every? simple-keyword? properties))
      (invalid-config ":properties must be a non-empty set of keywords without a namespace" entry))
    (when-not (and (set? allow) (every? #(or (number? %) (string? %) (qualified-symbol? %)) allow))
      (invalid-config ":allow must be a set of numbers, strings and symbols with a namespace" entry))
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
