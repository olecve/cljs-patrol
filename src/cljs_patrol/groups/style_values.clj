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

(defn- plain-text?
  "True when text has only ASCII letters, digits, spaces and the characters `.-#%(),`."
  [text]
  (boolean (re-matches #"[A-Za-z0-9 .#%(),-]*" text)))

(defn- literal-value?
  "True when a form is a number, a string or keyword of [[plain-text?]], or a vector of only such forms.

  A vector can hold such vectors too. Other characters can change where a part starts: an escape, a comment, `!important` that the reader drops, or a space
  that CSS reads as a letter."
  [loc]
  (case (z/tag loc)
    :token (let [value (literal loc)]
             (or (number? value)
                 (and (string? value) (plain-text? value))
                 (and (keyword? value) (plain-text? (name value)))))
    :vector (every? literal-value? (parser/written-child-locs loc))
    false))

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
  "Return the name of the candidate that loc calls. A core form counts only when written with its own name."
  [loc ns-info candidates bound?]
  (when (= :list (z/tag loc))
    (let [resolved (heads/resolve-head loc ns-info candidates bound?)]
      (when (and resolved
                 (or (not= "cljs.core" (namespace resolved))
                     (= (name resolved) (some-> loc z/down parser/sym-name))))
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

(defn- printed-number
  "Return the text JavaScript prints for a number, or nil for a ratio, an infinite number, and where it can use an exponent."
  [value]
  (when (and (not (ratio? value)) (Double/isFinite (double value)))
    (let [exact (bigdec value)]
      (when (or (zero? exact) (<= 1e-6M (abs exact) 1e15M))
        (.toPlainString (.stripTrailingZeros exact))))))

(defn- printed-literal
  "Return the text ClojureScript's `str` gives for a literal, or nil for a form whose text is not known here."
  [loc]
  (let [value (literal loc)
        source (parser/raw loc)]
    (cond
      (= "nil" source) ""
      (number? value) (printed-number value)
      (str/starts-with? source "::") nil
      (or (string? value) (boolean? value) (keyword? value) (char? value)) (str value))))

(defn- local?
  "True when a form around loc binds the bare name at that place."
  [loc bare-name]
  (boolean (some #(contains? (:platforms %) :cljs) (heads/binding-scopes loc bare-name))))

(defn- own-full-name
  "Return the full name of a `def` of a file.

  In a file without an `ns` form the name has no namespace, so no `ns/*` of `:allow` lists it."
  [ns-info def-name]
  (if (:without-ns-form? ns-info)
    (symbol def-name)
    (symbol (:ns-name ns-info) def-name)))

(defn- bare-full-name
  "Return the full name that a symbol without a namespace refers to, or nil for a parameter or a local.

  No form that the rule follows binds a name, so in a declaration only its parameters can be locals."
  [loc {:keys [ns-info bound? props?]}]
  (let [value (literal loc)]
    (when (and (simple-symbol? value)
               (not (or (bound? (name value)) (and props? (local? loc (name value))))))
      (or (parser/resolve-full-symbol (name value) ns-info)
          (own-full-name ns-info (name value))))))

(defn- trim-important
  "Drop a trailing `!important` from the last text of a value's items."
  [items]
  (let [written (reverse (take-while char? (rseq items)))
        kept (str/replace (apply str written) #"(?i)\s*!important\s*$" "")]
    (into (subvec items 0 (- (count items) (count written))) kept)))

(defn- value-items
  "Return a value as a vector of characters and forms, or nil for a value the rule leaves alone.

  A form is `{:symbol full-name}`, with nil for a form whose text is not known. Keeping it apart from the
  characters lets any character be text. A symbol without a namespace that is the whole value is
  `{:symbol full-name :bare? true}`, and counts only when a `def` of the run gives it a value. As a part of a value, it
  stays unknown: a `str` call and a Garden vector can print its value in another way than the `def` reads."
  [loc {:keys [ns-info part?]
        :as context}]
  (if (= :list (z/tag loc))
    (->> loc
         parser/written-child-locs
         rest
         (reduce (fn [items arg]
                   (if-let [text (printed-literal arg)]
                     (into items text)
                     (conj items {:symbol (when (qualified-symbol? (literal arg)) (checked-value arg ns-info))})))
                 [])
         trim-important)
    (if-let [full-name (when-not part? (bare-full-name loc context))]
      [{:symbol full-name
        :bare? true}]
      (when-some [checked (checked-value loc ns-info)]
        (if (symbol? checked)
          [{:symbol checked}]
          (vec checked))))))

(declare renderings)

(defn- vector-renderings
  "Return the possible values of a vector, where the elements that have a choice change one at a time."
  [loc separator {:keys [ns-info bound?]
                  :as context}]
  (let [elements (for [element (parser/written-child-locs loc)]
                   (or (seq (mapcat #(renderings % :space (assoc context :part? true)) (results element ns-info bound?)))
                       [[{:symbol nil}]]))
        usual (mapv first elements)
        others (for [[index choices] (map-indexed vector elements)
                     choice (rest choices)]
                 (assoc usual index choice))]
    (when (seq usual)
      (map #(into [] cat (interpose [separator] %)) (cons usual others)))))

(defn- renderings
  "Return the items of each value that a form can give.

  Garden joins a vector with commas, and a vector inside it with spaces. The items then hold the separator as a keyword.
  A vector in a props map is data, since Garden does not read it."
  [loc separator {:keys [props?]
                  :as context}]
  (if (= :vector (z/tag loc))
    (when-not props? (vector-renderings loc separator context))
    (some-> (value-items loc context) vector)))

(defn- split-items
  "Split items at each separator outside quotes, escapes and parentheses. Keep empty parts."
  [items separator?]
  (loop [[item & remaining] items
         depth 0
         quote-mark nil
         part []
         parts []]
    (cond
      (nil? item) (conj parts part)
      (= \\ item) (recur (rest remaining) depth quote-mark (into (conj part item) (take 1 remaining)) parts)
      quote-mark (recur remaining depth (when (not= quote-mark item) quote-mark) (conj part item) parts)
      (and (zero? depth) (separator? item)) (recur remaining depth nil [] (conj parts part))
      :else (recur remaining
                   (case item
                     \( (inc depth)
                     \) (max 0 (dec depth))
                     depth)
                   (when (contains? #{\" \'} item) item)
                   (conj part item)
                   parts))))

(defn- blank-item? [item]
  (and (char? item) (Character/isWhitespace ^char item)))

(defn- items->text
  "Return the trimmed text of items, or nil when a form is among them."
  [items]
  (let [separators {:comma ", "
                    :space " "}
        texts (map #(if (char? %) % (separators %)) items)]
    (when (every? some? texts)
      (str/trim (apply str texts)))))

(defn- variable-call
  "Read a part that is one `var(--name)` or `var(--name, fallback)` call. The fallback is nil when none is written."
  [part]
  (when (and (= "var(" (some-> (items->text (take 4 part)) str/lower-case))
             (= \) (peek part)))
    (let [[variable & after] (split-items (subvec part 4 (dec (count part))) #{\,})
          variable-name (items->text variable)]
      (when (some-> variable-name (str/starts-with? "--"))
        {:variable variable-name
         :fallback (when (seq after)
                     (->> after (mapcat #(cons \, %)) rest vec))}))))

(declare references)

(defn- allowed-symbol?
  "True when `allow` lists a token, or lists `ns/*` for the namespace of the token."
  [allow full-name]
  (and (qualified-symbol? full-name)
       (or (contains? allow full-name)
           (contains? allow (symbol (namespace full-name) "*")))))

(defn- part-references [allow part]
  (let [text (items->text part)
        {:keys [variable fallback]} (variable-call part)]
    (cond
      (contains? allow text) nil
      variable (conj (if fallback (references allow fallback) #{})
                     {:variable variable
                      :fallback? (some? fallback)})
      text [:raw]
      (= 1 (count part)) (let [{full-name :symbol
                                :as item} (first part)]
                           (when-not (or (nil? full-name) (allowed-symbol? allow full-name))
                             [item])))))

(defn- element-references
  "Return what keeps one element of a value from being allowed.

  When the element has more than one part and raw text is among them, in a part or a fallback, the value is reported
  where it is written. Its variables are then not followed, since they can hold a value of another kind, such as the
  color of a shadow."
  [allow element]
  (when-not (contains? allow (items->text element))
    (if-let [parts (seq (filter seq (split-items element blank-item?)))]
      (let [found (mapcat #(part-references allow %) parts)]
        (if (and (next parts) (some #{:raw} found))
          (remove :variable found)
          found))
      [:raw])))

(defn- references
  "Return what keeps a value from being allowed as written.

  An empty set means that the value is allowed. An element is `:raw` for text that is not on the list,
  `{:symbol full-name}` for a token that is not on it, with `:bare? true` for a symbol without a namespace, or
  `{:variable name :fallback? boolean}`. A part that joins text
  and a form adds nothing, since its text is not known."
  [allow items]
  (if (contains? allow (items->text items))
    #{}
    (let [elements (remove (comp keyword? first) (partition-by keyword? items))]
      (into #{} (mapcat #(element-references allow %)) (or (seq elements) [[]])))))

(defn- property-name [loc]
  (let [value (literal loc)]
    (cond
      (keyword? value) (keyword (name value))
      (string? value) (keyword value))))

(defn- variable-name
  "Return the name of the CSS variable that a key sets, or nil for another key."
  [loc]
  (let [value (literal loc)
        text (if (keyword? value) (name value) value)]
    (when (and (string? text) (str/starts-with? text "--"))
      text)))

(defn- style-call? [loc ns-info bound?]
  (and (= :list (z/tag loc))
       (or (called-core-name loc ns-info style-calls bound?)
           (heads/resolve-head loc ns-info at-rules bound?))))

(defn- selector-head
  "Return the text of a selector vector's head: the forms before its first style map or block.

  Without a map or block written in the vector, the head ends at the first call that gives a style."
  [children ns-info bound?]
  (let [block? #(contains? #{:map :vector :namespaced-map :meta} (z/tag %))
        head (if (some block? children)
               (take-while (complement block?) children)
               (concat (take 1 children)
                       (take-while #(not (style-call? % ns-info bound?)) (rest children))))]
    (str/join " " (map parser/raw head))))

(defn- style-name
  "Return the full name a symbol in a style position refers to, or nil for a local."
  [loc {:keys [ns-info]
        :as context}]
  (let [value (literal loc)]
    (when (symbol? value)
      (if (namespace value)
        (checked-value loc ns-info)
        (bare-full-name loc context)))))

(defn- selector-text
  "Return the text of a selector form, a keyword without a namespace or a string, or nil for another form."
  [form]
  (cond
    (simple-keyword? form) (name form)
    (string? form) form))

(defn- head-texts
  "Return the text of each selector of a Spade vector, with nil for a token that is not one.

  The result is nil when a form before the blocks is not a token. The selectors are keywords without a namespace and strings, written before maps and vectors. Any other form, such as
  a call, a symbol or metadata, can change the selector, so the vector names no selector here."
  [children]
  (let [[head body] (split-with #(= :token (z/tag %)) children)
        texts (map (comp selector-text literal) head)]
    (when (and (seq texts)
               (every? #(contains? #{:map :vector} (z/tag %)) body))
      texts)))

(declare style-parts)

(defn- pairs [locs selector {:keys [heads]}]
  (for [[key value] (partition 2 locs)]
    {:key key
     :value value
     :selector selector
     :heads heads}))

(defn- step-parts
  "Read one step of a `->` or `cond->` over a style map."
  [step selector {:keys [ns-info bound?]
                  :as context}]
  (let [args (rest (parser/written-child-locs step))]
    (case (called-core-name step ns-info '#{cljs.core/assoc cljs.core/merge reagent.core/merge-props} bound?)
      "assoc" (pairs args selector context)
      ("merge" "merge-props") (mapcat #(style-parts % selector context) args)
      nil)))

(defn- call-parts [loc selector {:keys [ns-info bound?]
                                 :as context}]
  (let [args (rest (parser/written-child-locs loc))
        read-all (partial mapcat #(style-parts % selector context))
        changed (assoc context :changed? true)
        read-changed (partial mapcat #(style-parts % selector changed))
        call (called-core-name loc ns-info style-calls bound?)]
    (case call
      nil (when (heads/resolve-head loc ns-info at-rules bound?)
            (read-all (rest args)))
      "list" (read-all args)
      ("merge" "merge-props") (read-changed args)
      "assoc" (concat (read-changed (take 1 args)) (pairs (rest args) selector context))
      "->" (concat (read-changed (take 1 args))
                   (mapcat #(step-parts % selector changed) (rest args)))
      "cond->" (concat (read-changed (take 1 args))
                       (mapcat #(step-parts % selector changed) (take-nth 2 (drop 2 args))))
      (read-all (branch-results call args)))))

(defn- style-parts
  "Return what a form in a style position holds.

  That is `{:key :value :selector}` for each property, and `{:style full-name}` for each symbol
  that can name a shared style. With `:props?` the form is a props map, so a vector is an element and not a block."
  [loc selector {:keys [ns-info bound? props?]
                 :as context}]
  (case (z/tag loc)
    :map (pairs (parser/written-child-locs loc) selector context)
    :vector (when-not props?
              (let [children (parser/written-child-locs loc)
                    selector (conj selector (selector-head children ns-info bound?))
                    body (if (contains? #{:map :vector} (some-> children first z/tag)) children (rest children))
                    context (update context :heads (fnil conj []) (when-not (:changed? context) (head-texts children)))]
                (mapcat #(style-parts % selector context) body)))
    :list (call-parts loc selector context)
    :token (when-let [full-name (style-name loc context)]
             [{:style full-name}])
    nil))

(defn- written-text
  "Return the source of a value, with a call or a vector on one line so that its layout is no part of a baseline identity."
  [loc]
  (let [on-one-line #(str/replace % #"\s*\n\s*" " ")]
    (case (z/tag loc)
      :list (on-one-line (parser/raw loc))
      :vector (-> (parser/raw loc)
                  (str/replace #"\[\s*\n\s*" "[")
                  (str/replace #"\s*\n\s*\]" "]")
                  on-one-line)
      (parser/raw loc))))

(defn- joins-with-spaces?
  "True when a `str` call gives more than one value with spaces between them.

  A value that ends with `!important` is left alone, since a Garden vector cannot write it."
  [loc {:keys [ns-info bound?]
        :as context}]
  (and (called-core-name loc ns-info '#{cljs.core/str} bound?)
       (not (re-find #"(?i)!important" (parser/raw loc)))
       (< 1 (count (filter seq (split-items (value-items loc context) blank-item?))))))

(defn- read-values
  "Return each value that a part can take, with its place and its items, for a value the rule checks.

  With `:spade?` a value also says whether `str` joins it with spaces."
  [{:keys [key value selector heads]}
   {:keys [ns-info bound? file top-level spade?]
    :as context}]
  (for [result (results value ns-info bound?)
        :let [possible (renderings result :comma context)]
        :when (seq possible)
        :let [[row col] (parser/position result)]]
    {:type :unlisted-style-value
     :kw (some-> key property-name)
     :top-level top-level
     :selector selector
     :heads heads
     :value (written-text result)
     :form (written-text result)
     :file file
     :row row
     :col col
     :renderings possible
     :literal? (literal-value? result)
     :joined? (boolean (and spade? (joins-with-spaces? result context)))}))

(def ^:private space-separated
  "The properties that take more than one value, with spaces and never with commas."
  #{:backdrop-filter :border :border-block :border-block-color :border-block-end :border-block-start
    :border-block-style :border-block-width :border-bottom :border-bottom-left-radius :border-bottom-right-radius
    :border-color :border-end-end-radius :border-end-start-radius :border-image :border-image-outset
    :border-image-repeat :border-image-slice :border-image-width :border-inline :border-inline-color
    :border-inline-end :border-inline-start :border-inline-style :border-inline-width :border-left :border-radius
    :border-right :border-spacing :border-start-end-radius :border-start-start-radius :border-style :border-top
    :border-top-left-radius :border-top-right-radius :border-width :columns :filter :flex :flex-flow :gap
    :grid-auto-columns :grid-auto-flow :grid-auto-rows :grid-gap :grid-template-areas :grid-template-columns
    :grid-template-rows :inset :inset-block :inset-inline :list-style :margin :margin-block :margin-inline
    :object-position :outline :overflow :overscroll-behavior :padding :padding-block :padding-inline
    :perspective-origin :place-content :place-items :place-self :scroll-margin :scroll-margin-block
    :scroll-margin-inline :scroll-padding :scroll-padding-block :scroll-padding-inline :text-decoration :transform
    :transform-origin})

(defn- allowed-at
  "Return the values that an entry allows below the selector heads of a Spade style.

  They are its `:allow`, and the values of `:allow-under` for each set of selectors that holds every selector of a
  head."
  [{:keys [allow allow-under]} heads]
  (into allow
        (for [[selectors values] allow-under
              :when (some #(and % (every? selectors %)) heads)
              value values]
          value)))

(defn- lower-case
  "Lower the case of text the same way on every machine, whatever its locale."
  [^String text]
  (.toLowerCase text java.util.Locale/ROOT))

(defn- skip-word?
  "True when text can be a part of a value: not blank, and without whitespace, commas or parentheses."
  [text]
  (and (string? text)
       (seq text)
       (not-any? #(or (Character/isWhitespace ^char %) (contains? #{\, \( \)} %)) text)))

(defn- skipped?
  "True when a part of a written value is one of the words of `skip-parts`, in any case."
  [skip-parts items]
  (some #(contains? skip-parts (some-> (items->text %) lower-case))
        (split-items items #(or (blank-item? %) (= :space %) (= :comma %)))))

(defn- problems
  "Return the [[references]] of each value a form can give, and `:comma` when Garden joins one with commas by mistake.

  A property without an entry has no list, so only the commas count. A value with a word of `:skip-parts` has no
  references."
  [{:keys [skip-parts]
    :as entry} heads property {:keys [renderings literal?]}]
  (cond-> (into #{}
                (when entry
                  (mapcat #(when-not (and literal? (skipped? skip-parts %)) (references (allowed-at entry heads) %))
                          renderings)))
    (and (contains? space-separated property) (some #(some #{:comma} %) renderings))
    (conj :comma)))

(defn- findings
  "Return the values with [[problems]]. [[reported-values]] looks up the variables and tokens in them."
  [entries parts context]
  (for [{:keys [key]
         :as part} parts
        :when key
        :let [property (property-name key)
              entry (get entries property)]
        :when (or entry (contains? space-separated property))
        found (read-values part context)
        :when (or (seq (problems entry (:heads found) property found)) (:joined? found))]
    (assoc found :entry entry :property property)))

(defn- variables
  "Return a record for each CSS variable that parts set, with the values that the rule can read."
  [parts context]
  (for [{:keys [key]
         :as part} parts
        :let [variable (some-> key variable-name)]
        :when variable]
    {:type ::variable
     :variable variable
     :values (vec (read-values part context))}))

(defn- style-uses
  "Return the shared styles that parts name, for one property, or for every property when it is nil."
  [parts property]
  (->> parts
       (keep :style)
       distinct
       (map (fn [style]
              {:type ::style-use
               :style style
               :property property}))))

(defn- top-level-name [form]
  (some-> form parser/written-child-locs second heads/unwrap-meta parser/sym-name))

(defn- read-declaration [entries form ns-info file]
  (let [bound? (if (= 'spade.core/defglobal (heads/resolve-head form ns-info declarations))
                 #{}
                 (->> (heads/arities (some-> form z/down z/right))
                      (mapcat #(heads/binding-names (z/node (:params %))))
                      set))
        context {:ns-info ns-info
                 :bound? bound?
                 :spade? true
                 :file file
                 :top-level (top-level-name form)}
        parts (->> form
                   parser/written-child-locs
                   (drop 2)
                   (filter #(contains? #{:map :vector :list :token} (z/tag %)))
                   (mapcat #(style-parts % [] context)))]
    (concat (findings entries parts context)
            (when (seq entries) (variables parts context))
            (style-uses parts nil))))

(defn- constant
  "Return the values that a `def` gives to its name, for a value that a symbol without a namespace can stand for.

  A finding in them is at the `def`, with the name of the `def` as its property. The use can be a props map, which Garden
  does not read, so a vector in the value is left alone, as in props."
  [full-name value context]
  {:type ::constant
   :symbol full-name
   :values (when (contains? #{:token :multi-line :list} (some-> value z/tag))
             (mapv #(assoc % :kw (keyword (name full-name)))
                   (read-values {:value value
                                 :selector []}
                                (assoc context :props? true))))})

(defn- read-def
  "Return what a `def` holds.

  Its style values are one held record, which counts only when a style uses the name."
  [entries form ns-info file]
  (let [context {:ns-info ns-info
                 :bound? #{}
                 :changed? true
                 :file file
                 :top-level (top-level-name form)}
        value (->> form parser/written-child-locs (drop 2) last)
        parts (when (contains? #{:map :vector :list :token} (some-> value z/tag))
                (style-parts value [] context))
        found (findings entries parts context)
        styles (keep :style parts)]
    (when (:top-level context)
      (let [full-name (own-full-name ns-info (:top-level context))]
        (concat (when (seq entries) (variables parts context))
                (when (seq entries) [(constant full-name value context)])
                (when (and (seq entries) (= :token (some-> value z/tag)))
                  [{:type ::alias
                    :symbol full-name
                    :target (first styles)}])
                (when (or (seq found) (seq styles))
                  [{:type ::shared-style
                    :style full-name
                    :findings (vec found)
                    :styles (vec styles)}]))))))

(defn- handle-file
  "Read the Spade declarations and the `def` forms of a file.

  A name with more than one `def` is ambiguous: it is not read, and is marked so that no other file's `def` of it counts."
  [entries loc ns-info file]
  (let [forms (->> (iterate z/right loc)
                   (take-while some?)
                   (filter #(= :list (z/tag %))))
        defs (filter #(heads/resolve-head % ns-info '#{cljs.core/def}) forms)
        name-counts (frequencies (map top-level-name defs))]
    {:usages
     (vec (concat (->> forms
                       (filter #(heads/resolve-head % ns-info declarations))
                       (mapcat #(read-declaration entries % ns-info file)))
                  (->> defs
                       (filter #(= 1 (get name-counts (top-level-name %))))
                       (mapcat #(read-def entries % ns-info file)))
                  (when (seq entries)
                    (for [[def-name def-count] name-counts
                          :when (and def-name (< 1 def-count))]
                      {:type ::ambiguous
                       :symbol (own-full-name ns-info def-name)}))))}))

(defn- component
  "Return the full name of a Hiccup vector's component, or nil for a tag, a local or an unknown head."
  [loc ns-info]
  (let [head (z/down loc)
        value (some-> head literal)]
    (when (and (symbol? value)
               (not (and (nil? (namespace value)) (local? loc (name value)))))
      (or (parser/resolve-full-symbol (parser/raw head) ns-info)
          (when (some-> (namespace value) (str/includes? ".")) value)
          (when-not (namespace value) (symbol (:ns-name ns-info) (name value)))))))

(defn- names-component? [{:keys [components]} full-name]
  (and (set? components)
       full-name
       (or (contains? components full-name)
           (contains? components (symbol (namespace full-name) "*")))))

(defn- enclosing-top-level [loc]
  (->> (iterate z/up loc)
       (take-while #(and % (not= :forms (z/tag %))))
       last
       top-level-name))

(def ^:private binding-heads
  #{"let" "let*" "loop" "loop*" "when-let" "if-let" "when-some" "if-some" "when-first" "binding" "with-redefs"
    "with-open" "with-let" "with-local-vars" "doseq" "for" "dotimes" "go-loop"})

(defn- binding-vector?
  "True for the bindings of a form such as `let`, and for those after `:let` in a `for` or `doseq`."
  [loc]
  (let [form (z/up loc)]
    (case (some-> form z/tag)
      :list (and (contains? binding-heads (parser/sym-name (z/down form)))
                 (identical? (z/node loc) (some-> form parser/written-child-locs second z/node)))
      :vector (= :let (some-> loc z/left literal))
      false)))

(defn- element-head
  "Return the head of a vector that can be an element with props, or nil.

  Most vectors are data, so this looks only at two tags before it reads anything."
  [loc]
  (let [head (z/down loc)]
    (when (and (= :token (some-> head z/tag))
               (contains? #{:map :list} (some-> loc parser/written-child-locs second z/tag))
               (or (symbol? (literal head))
                   (hiccup/html-tag? (hiccup/parse-tag (parser/raw head))))
               (not (binding-vector? loc)))
      head)))

(defn- prop-pairs
  "Return the parts of a props map whose key is a keyword without a namespace."
  [loc selector context]
  (filter #(some-> (:key %) literal simple-keyword?)
          (style-parts loc selector context)))

(defn- nested-style-parts
  "Return the style parts in the `:style` prop and in the props that `nested-props` names.

  A nested props map can hold a `:style` prop of its own."
  [parts nested-props context]
  (mapcat (fn [{:keys [key value selector]}]
            (let [prop (literal key)
                  inside (conj selector (parser/raw key))]
              (when (contains? #{:map :list :token} (z/tag value))
                (cond
                  (= :style prop) (style-parts value inside context)
                  (contains? nested-props prop)
                  (let [nested (prop-pairs value inside context)]
                    (concat nested (nested-style-parts nested nested-props context)))))))
          parts))

(defn- prop-usages
  "Return the findings and style uses in an element's props, as `:named` for a component in a set and `:hiccup` for the rest."
  [entries parts head context]
  (let [component-name (component (z/up head) (:ns-info context))
        entries-where (fn [checked?] (into {} (filter (comp checked? val)) entries))]
    {:named (findings (entries-where #(names-component? % component-name)) parts context)
     :hiccup (concat (variables (nested-style-parts parts (into #{} (mapcat :nested-props) (vals entries)) context) context)
                     (when (symbol? (literal head))
                       (findings (entries-where #(= :all (:components %))) parts context))
                     (mapcat (fn [[nested-props same-props]]
                               (let [nested (nested-style-parts parts nested-props context)]
                                 (concat (findings (into {} same-props) nested context)
                                         (mapcat #(style-uses nested %) (map key same-props)))))
                             (group-by (comp :nested-props val) entries)))}))

(defn- handle-vector [entries loc ns-info file]
  (when-let [head (element-head loc)]
    (let [context {:ns-info ns-info
                   :bound? #{}
                   :props? true
                   :file file
                   :top-level (enclosing-top-level loc)}
          parts (prop-pairs (second (parser/written-child-locs loc)) [(parser/raw head)] context)]
      (when (seq parts)
        (let [{:keys [named hiccup]} (prop-usages entries parts head context)]
          (when (or (seq named) (seq hiccup))
            (let [enclosing (hiccup/enclosing-forms loc)
                  rendered? (and (not-any? enclosing [:unrendered :style-decl :ns])
                                 (not (hiccup/re-frame-vector? loc ns-info)))]
              {:usages
               (vec (concat (when rendered? named)
                            (when (and rendered? (not (contains? enclosing :data-def))) hiccup)))})))))))

(defn- shared-findings
  "Return the findings in the shared styles that a style uses, directly or through another shared style.

  A use can count for one property only, so the walk follows pairs of a style and a property."
  [usages]
  (let [shared (group-by :style (filter #(= ::shared-style (:type %)) usages))]
    (loop [pending (into [] (comp (filter #(= ::style-use (:type %))) (map (juxt :style :property))) usages)
           seen #{}
           found #{}]
      (if-let [[style property :as use] (peek pending)]
        (if (contains? seen use)
          (recur (pop pending) seen found)
          (let [definitions (get shared style)]
            (recur (into (pop pending) (for [inner (mapcat :styles definitions)] [inner property]))
                   (conj seen use)
                   (into found (filter #(or (nil? property) (= property (:kw %)))) (mapcat :findings definitions)))))
        found))))

(defn- listed-alias?
  "True when a token is a `def` of a listed token, directly or through other such names."
  [aliases allow full-name]
  (loop [current full-name
         seen #{}]
    (cond
      (allowed-symbol? allow current) true
      (or (nil? current) (contains? seen current)) false
      :else (recur (get aliases current) (conj seen current)))))

(defn- alias-targets
  "Return the token that each `def` names.

  A name is left out when one of its `def`s names another value or another token, or when a file has more than one
  `def` of it."
  [usages]
  (let [by-name (group-by :symbol (filter #(contains? #{::alias ::constant ::ambiguous} (:type %)) usages))]
    (into {}
          (for [[full-name records] by-name
                :let [types (frequencies (map :type records))
                      targets (->> records (filter #(= ::alias (:type %))) (map :target) distinct)]
                :when (and (not (contains? types ::ambiguous))
                           (= (get types ::alias) (get types ::constant))
                           (= 1 (count targets)))]
            [full-name (first targets)]))))

(defn- looked-up-findings
  "Return a finding for each rule that a value breaks after a lookup of its variables and tokens, in the order found.

  A variable that the files set is checked at each place that sets it, against the list of the property that uses it,
  below the selectors of that use.
  A symbol without a namespace is checked in the same way at its `def`, and is left alone when the run has none or more
  than one."
  [usages found]
  (let [assigned (group-by :variable (filter #(= ::variable (:type %)) usages))
        ambiguous (into #{} (comp (filter #(= ::ambiguous (:type %))) (map :symbol)) usages)
        constants (into {}
                        (for [[full-name definitions] (group-by :symbol (filter #(= ::constant (:type %)) usages))
                              :when (and (= 1 (count definitions)) (not (contains? ambiguous full-name)))]
                          [full-name definitions]))
        aliases (alias-targets usages)
        reported? (fn [allow {:keys [variable fallback? bare?]
                              full-name :symbol
                              :as reference}]
                    (cond
                      (= :comma reference) false
                      (= :raw reference) true
                      variable (not (or fallback? (contains? assigned variable)))
                      bare? false
                      :else (not (listed-alias? aliases allow full-name))))
        followed-values (fn [[kind target]]
                          (mapcat :values (get (if (= :variable kind) assigned constants) target)))]
    (loop [pending (into clojure.lang.PersistentQueue/EMPTY found)
           seen #{}
           reported []]
      (if-let [{:keys [entry property heads]
                :as current} (peek pending)]
        (let [needed (problems entry heads property current)
              unlisted? (some #(reported? (allowed-at entry heads) %) needed)
              followed (->> needed
                            (keep #(cond
                                     (:variable %) [:variable (:variable %)]
                                     (:bare? %) [:symbol (:symbol %)]))
                            (map #(vector % entry property heads))
                            (remove seen))]
          (recur (into (pop pending)
                       (for [[target] followed
                             value (followed-values target)]
                         (assoc value :entry entry :property property :heads heads)))
                 (into seen followed)
                 (cond-> reported
                   unlisted? (conj (assoc current :hint (:message entry)))
                   (contains? needed :comma) (conj (assoc current :type :comma-joined-value)))))
        (map #(dissoc % :entry :property :renderings :joined? :heads :literal?) reported)))))

(defn- joined-findings
  "Return a finding for each value in a Spade declaration that `str` joins with spaces, for the checked properties."
  [checked found]
  (for [{:keys [joined? kw]
         :as finding} found
        :when (and joined? (contains? checked kw))]
    (-> finding
        (assoc :type :str-joined-value)
        (dissoc :entry :property :renderings :joined? :heads :literal?))))

(defn- merge-findings
  "Return one finding for the findings at one place, with the hint of each list that the value is not on."
  [findings]
  (let [finding (apply min-key (comp count :selector) findings)]
    (cond-> finding
      (:hint finding) (assoc :hint (->> findings
                                        (map :hint)
                                        distinct
                                        sort
                                        (str/join " "))))))

(defn- reported-values
  "Return every finding once. A vector in a style can also look like an element, and then both readers report its value."
  [joined-properties usages]
  (->> (let [found (filter #(= :unlisted-style-value (:type %)) usages)]
         (concat (looked-up-findings usages (concat found (shared-findings usages)))
                 (joined-findings joined-properties found)))
       (group-by (juxt :type :file :row :col :kw))
       vals
       (map merge-findings)
       (sort-by (juxt :file :row :col))
       vec))

(defn- analyze*
  "Look up shared styles, variables and tokens in the whole run, and group the findings in the files of this root by rule."
  [joined-properties {:keys [usages usages-in-run]}]
  (let [files (into #{} (mapcat #(map :file (concat [%] (:values %) (:findings %)))) usages)]
    (merge {:unlisted-style-value []
            :comma-joined-value []
            :str-joined-value []}
           (->> (or usages-in-run usages)
                (reported-values joined-properties)
                (filter #(contains? files (:file %)))
                (group-by :type)))))

(defrecord StyleValuesGroup [entries joined-properties]
  group/RuleGroup
  (group-id [_] :style-values)
  (group-name [_] "Style values")
  (parse-handlers [_] (cond-> {:handle-file (partial handle-file entries)}
                        (seq entries) (assoc :handle-vector (partial handle-vector entries))))
  (analyze [_ evidence] (analyze* joined-properties evidence))
  (summary-lines [_ {:keys [comma-joined-value str-joined-value unlisted-style-value]}]
    (cond->> [["Values joined with commas:" (count comma-joined-value)]
              ["Values joined with str:" (count str-joined-value)]]
      (seq entries) (cons ["Unlisted style values:" (count unlisted-style-value)])))
  (failed? [_ {:keys [comma-joined-value]}] (boolean (seq comma-joined-value)))
  (suggestions [_]
    {:comma-joined-value
     "Garden joins a flat vector with commas, which this property does not take. Write [[…]] for spaces."
     :str-joined-value "Write the values as [[…]], and Garden joins them with spaces."
     :unlisted-style-value "Use a value from the property's allow list."})
  (docs-anchors [_]
    {:comma-joined-value "comma-joined-value"
     :str-joined-value "str-joined-value"
     :unlisted-style-value "unlisted-style-value"})
  (rule->tier [_]
    {:comma-joined-value :bugs
     :str-joined-value :cleanup
     :unlisted-style-value :cleanup})
  (default-levels [_]
    {:comma-joined-value :error
     :str-joined-value :warning
     :unlisted-style-value :warning})
  (platforms [_] #{:cljs})
  (file-extensions [_] group/cljs-extensions))

(defn- invalid-config [message value]
  (throw (ex-info (str ":style-values " message ", got " (binding [*print-namespace-maps* false] (pr-str value)))
                  {:style-values value})))

(defn- read-entry [entry]
  (when-not (map? entry)
    (invalid-config "entry must be a map" entry))
  (when-let [unknown (->> entry keys (remove #{:properties :allow :allow-under :skip-parts :components :nested-props :message}) seq)]
    (invalid-config (str "entry has unknown keys " (str/join ", " unknown)) entry))
  (let [{:keys [properties allow allow-under skip-parts components nested-props message]} entry
        allowed-value? #(or (number? %) (string? %) (qualified-symbol? %))]
    (when-not (and (set? properties) (seq properties) (every? simple-keyword? properties))
      (invalid-config ":properties must be a non-empty set of keywords without a namespace" entry))
    (when-not (and (set? allow) (every? allowed-value? allow))
      (invalid-config ":allow must be a set of numbers, strings and symbols with a namespace" entry))
    (when-not (or (not (contains? entry :allow-under))
                  (and (map? allow-under)
                       (seq allow-under)
                       (every? (fn [[selectors values]]
                                 (and (set? selectors)
                                      (seq selectors)
                                      (every? selector-text selectors)
                                      (set? values)
                                      (seq values)
                                      (every? allowed-value? values)))
                               allow-under)))
      (invalid-config (str ":allow-under must be a non-empty map from non-empty sets of selectors, keywords without a namespace or strings, "
                           "to non-empty sets of numbers, strings and symbols with a namespace")
                      entry))
    (when-not (or (not (contains? entry :skip-parts))
                  (and (set? skip-parts)
                       (seq skip-parts)
                       (every? skip-word? skip-parts)))
      (invalid-config ":skip-parts must be a non-empty set of words, strings without spaces, commas or parentheses" entry))
    (when-not (or (not (contains? entry :components))
                  (= :all components)
                  (and (set? components) (seq components) (every? qualified-symbol? components)))
      (invalid-config ":components must be :all or a non-empty set of symbols with a namespace" entry))
    (when-not (or (not (contains? entry :nested-props))
                  (and (set? nested-props) (seq nested-props) (every? simple-keyword? nested-props)))
      (invalid-config ":nested-props must be a non-empty set of keywords without a namespace" entry))
    (when-not (and (string? message) (not (str/blank? message)))
      (invalid-config ":message must be a non-blank string" entry))
    (let [read-allow (fn [values] (into #{} (map #(if (symbol? %) % (raw-text (if (number? %) (pr-str %) %)))) values))]
      (cond-> (assoc entry
                     :allow (read-allow allow)
                     :skip-parts (into #{} (map lower-case) skip-parts))
        allow-under (assoc :allow-under (apply merge-with
                                               into
                                               (for [[selectors values] allow-under]
                                                 {(into #{} (map selector-text) selectors) (read-allow values)})))))))

(defn- read-joined-properties
  "Return the properties that `str-joined-value` checks. Without `:properties` it checks every property that takes spaces."
  [option]
  (when-not (map? option)
    (invalid-config ":str-joined-value must be a map" option))
  (when-let [unknown (->> option keys (remove #{:properties}) seq)]
    (invalid-config (str ":str-joined-value has unknown keys " (str/join ", " unknown)) option))
  (let [{:keys [properties]
         :or {properties space-separated}} option]
    (when-not (and (set? properties) (seq properties) (every? space-separated properties))
      (invalid-config ":str-joined-value :properties must be a non-empty set of properties that take spaces" option))
    properties))

(defn make-group
  "Build the group from `:style-values`: a vector of allow-list entries, or a map with `:entries` and `:str-joined-value`."
  ([] (make-group []))
  ([config]
   (when-not (or (vector? config) (map? config))
     (invalid-config "must be a vector of entries or a map" config))
   (when-let [unknown (when (map? config) (seq (remove #{:entries :str-joined-value} (keys config))))]
     (invalid-config (str "has unknown keys " (str/join ", " unknown)) config))
   (let [entry-list (if (map? config) (get config :entries []) config)
         _ (when-not (vector? entry-list)
             (invalid-config ":entries must be a vector of entries" entry-list))
         entries (mapv read-entry entry-list)
         properties (mapcat :properties entries)]
     (when-let [repeated (seq (for [[property n] (frequencies properties) :when (< 1 n)] property))]
       (invalid-config (str "names " (str/join ", " repeated) " in more than one entry") config))
     (->StyleValuesGroup (into {} (for [entry entries property (:properties entry)] [property entry]))
                         (read-joined-properties (if (map? config) (get config :str-joined-value {}) {}))))))
