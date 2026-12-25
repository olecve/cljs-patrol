(ns cljs-patrol.groups.react-testing-library-cljs.callback-mock-atom
  (:require
   [cljs-patrol.groups.tests :as tests]
   [cljs-patrol.heads :as heads]
   [cljs-patrol.hiccup :as hiccup]
   [cljs-patrol.parser :as parser]
   [clojure.string :as str]
   [rewrite-clj.zip :as z]))

(defn- binding-name [init]
  (some (fn [[binding value]]
          (when (hiccup/same-node? init value)
            (hiccup/unqualified-symbol-name binding)))
        (partition 2 (parser/written-child-locs (z/up init)))))

(defn- ignored-form? [ns-info loc]
  (or (hiccup/unrendered-form? loc)
      (and (= :list (z/tag loc))
           (heads/resolve-head loc ns-info #{'cljs.core/comment 'cljs.core/quote}))))

(defn- syntax-quoted? [loc]
  (some #(= :syntax-quote (z/tag %)) (take-while some? (iterate z/up loc))))

(defn- later-uses [init local-name ns-info]
  (let [bindings (z/up init)
        scope (concat (parser/right-siblings init) (parser/right-siblings bindings))]
    (->> scope
         (mapcat #(tree-seq (fn [loc] (or (not (ignored-form? ns-info loc)) (syntax-quoted? loc)))
                            parser/written-child-locs
                            %))
         (filter #(and (= :token (z/tag %)) (= local-name (parser/raw %)))))))

(defn- bound-to? [usage init ns-info]
  (let [local-name (parser/raw usage)
        value (hiccup/lexically-bound-value usage local-name ns-info)]
    (and (hiccup/same-node? init value)
         (not (and (re-matches #"%([0-9]+|&)?" local-name)
                   (some #(= :fn (z/tag %)) (take-while some? (iterate z/up usage))))))))

(defn- literal-props [element ns-info]
  (when (= :vector (some-> element z/tag))
    (let [[head second-child third-child] (parser/written-child-locs element)
          props (if (contains? #{":>" ":f>"} (some-> head parser/raw)) third-child second-child)]
      (when (and (= :map (some-> props z/tag))
                 (or (parser/sym-name head) (parser/kw-node? head))
                 (not (hiccup/binding-or-parameter-vector? element))
                 (not (hiccup/re-frame-vector? element ns-info)))
        props))))

(defn- assertion-read? [usage lint-as ns-info]
  (let [parent (z/up usage)]
    (and (or (= :deref (z/tag parent))
             (and (= :list (z/tag parent))
                  (heads/resolve-head parent ns-info #{'cljs.core/deref})
                  (let [[_ arg & more] (parser/written-child-locs parent)]
                    (and (hiccup/same-node? usage arg) (empty? more)))))
         (some #(and (= :list (z/tag %))
                     (= "is" (tests/test-head lint-as % ns-info))
                     (nil? (hiccup/lexically-bound-value % (parser/raw (z/down %)) ns-info)))
               (take-while #(and % (nil? (literal-props % ns-info))) (iterate z/up (z/up parent)))))))

(defn- assoc-entries [loc ns-info]
  (when (heads/resolve-head loc ns-info #{'cljs.core/assoc})
    (let [parent (z/up loc)
          step? (and (= :list (some-> parent z/tag))
                     (heads/resolve-head parent ns-info #{'cljs.core/->})
                     (some #(hiccup/same-node? % loc) (drop 2 (parser/written-child-locs parent))))]
      (drop (if step? 1 2) (parser/written-child-locs loc)))))

(defn- inside-re-frame-vector? [loc ns-info]
  (some #(and (= :vector (z/tag %)) (hiccup/re-frame-vector? % ns-info)) (take-while some? (iterate z/up loc))))

(defn- event-prop? [callback ns-info]
  (let [container (z/up callback)
        element (z/up container)
        entries (case (z/tag container)
                  :list (when-not (inside-re-frame-vector? container ns-info)
                          (assoc-entries container ns-info))
                  :map (when (hiccup/same-node? container (literal-props element ns-info))
                         (parser/written-child-locs container))
                  nil)]
    (some (fn [[k v]]
            (and (hiccup/same-node? v callback)
                 (parser/kw-node? k)
                 (str/starts-with? (name (z/sexpr k)) "on-")))
          (partition 2 entries))))

(defn- single-event-callback? [callback bindings ns-info]
  (or (event-prop? callback ns-info)
      (when (hiccup/same-node? bindings (z/up callback))
        (when-let [local-name (binding-name callback)]
          (let [[usage & others] (later-uses callback local-name ns-info)]
            (and usage (empty? others) (bound-to? usage callback ns-info) (event-prop? usage ns-info)))))))

(defn- callback-params
  "Return the written parameters when the mutation is the callback's whole body."
  [callback mutation ns-info]
  (if (= :fn (z/tag callback))
    (when (hiccup/same-node? callback mutation) ["%"])
    (let [[_ params body & more] (parser/written-child-locs callback)]
      (when (and (= :list (z/tag callback))
                 (heads/resolve-head callback ns-info #{'cljs.core/fn})
                 (= :vector (some-> params z/tag))
                 (hiccup/same-node? body mutation) (empty? more))
        (mapv hiccup/unqualified-symbol-name (parser/written-child-locs params))))))

(defn- core-update [loc ns-info]
  (when-let [op (some-> loc parser/sym-name (#{"conj" "inc"}))]
    (let [written (parser/raw loc)
          resolved (parser/resolve-import-at loc ns-info)]
      (when (and (nil? (hiccup/lexically-bound-value loc written ns-info))
                 (if (and (= op written) (nil? resolved))
                   (not (heads/core-name-shadowed? ns-info op))
                   (= (symbol "cljs.core" op) (parser/normalize-core-symbol (or resolved (symbol written))))))
        op))))

(defn- mutation-shape [mutation params shorthand? ns-info]
  (let [[_ _ & operands] (parser/written-child-locs mutation)
        [value & args] operands
        takes-argument? (and (= 1 (count params)) (some? (first params)))
        ignores-argument? (or shorthand? (= [] params) (= ["_"] params))]
    (condp = (heads/resolve-head mutation ns-info #{'cljs.core/reset! 'cljs.core/swap!})
      'cljs.core/reset! (when (and value (empty? args))
                          (cond
                            (and takes-argument? (= (first params) (parser/raw value))) :last
                            (and ignores-argument? (= "true" (parser/raw value))) :ran))
      'cljs.core/swap! (case (core-update value ns-info)
                         "conj" (when (and takes-argument? (= params (map parser/raw args))) :conj)
                         "inc" (when (and ignores-argument? (empty? args)) :count)
                         nil)
      nil)))

(defn- enclosing-callback [usage]
  (let [mutation (z/up usage)]
    (if (= :fn (z/tag mutation)) mutation (z/up mutation))))

(defn- recording-shape [usage bindings ns-info]
  (let [mutation (z/up usage)
        shorthand? (= :fn (z/tag mutation))
        callback (enclosing-callback usage)]
    (when (and (contains? #{:list :fn} (z/tag mutation))
               (hiccup/same-node? usage (second (parser/written-child-locs mutation))))
      (when-let [params (callback-params callback mutation ns-info)]
        (when-let [shape (mutation-shape mutation params shorthand? ns-info)]
          (when (single-event-callback? callback bindings ns-info) shape))))))

(defn- callback-hint [shape]
  (case shape
    :conj (str "This atom records the callback's arguments, which react-testing-library-cljs.mocks/create does. "
               "Bind `[on-x calls] (mocks/create)`, pass on-x, and read @calls.")
    :last (str "This atom keeps the callback's latest argument, which react-testing-library-cljs.mocks/create records. "
               "Bind `[on-x calls] (mocks/create)`, pass on-x, and assert on (last @calls).")
    (str "This atom records that the callback ran, which react-testing-library-cljs.mocks/create does. "
         "Bind `[on-x calls] (mocks/create)`, pass on-x, and assert on (count @calls) or (seq @calls).")))

(def ^:private seeds
  "The starting values each shape needs for mocks/create, which starts from an empty vector, to be a drop-in."
  {:conj #{"[]"}
   :count #{"0"}
   :last #{"nil"}
   :ran #{"false" "nil"}})

(defn- atom-binding-name [loc ns-info]
  (let [bindings (z/up loc)
        scope (z/up bindings)]
    (when (and (= :vector (z/tag bindings))
               (= :list (some-> scope z/tag))
               (hiccup/same-node? bindings (second (parser/written-child-locs scope)))
               (= 2 (count (parser/written-child-locs loc)))
               (heads/resolve-head scope ns-info #{'cljs.core/let})
               (heads/resolve-head loc ns-info #{'cljs.core/atom})
               (not-any? (partial ignored-form? ns-info) (take-while some? (iterate z/up scope))))
      (binding-name loc))))

(defn finding [paths lint-as loc ns-info file]
  (when (and (= "atom" (some-> loc z/down parser/sym-name)) (tests/test-file? paths ns-info file))
    (when-let [local-name (atom-binding-name loc ns-info)]
      (let [[usage & others] (remove #(and (assertion-read? % lint-as ns-info) (bound-to? % loc ns-info))
                                     (later-uses loc local-name ns-info))]
        (when (and usage (empty? others) (bound-to? usage loc ns-info))
          (when-let [shape (recording-shape usage (z/up loc) ns-info)]
            (when (contains? (seeds shape) (some-> loc parser/written-child-locs second parser/raw))
              {:type :callback-mock-atom
               :kw (symbol local-name)
               :form (parser/source-snippet loc)
               :binding-form (str local-name " " (parser/source-snippet loc) " " (parser/source-snippet (enclosing-callback usage)))
               :test (parser/enclosing-definition-name loc)
               :file file
               :row (parser/position-row loc)
               :hint (callback-hint shape)})))))))
