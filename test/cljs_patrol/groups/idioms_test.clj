(ns cljs-patrol.groups.idioms-test
  (:require
   [cljs-patrol.baseline :as baseline]
   [cljs-patrol.group :as group]
   [cljs-patrol.groups.idioms :as idioms]
   [cljs-patrol.heads :as heads]
   [cljs-patrol.memory-fs :as memory-fs]
   [cljs-patrol.parser :as parser]
   [clojure.edn :as edn]
   [clojure.string :as str]
   [clojure.test :refer [deftest is]]
   [rewrite-clj.node :as n]
   [rewrite-clj.zip :as z]))

(def ^:private ns-info
  {:ns-name "app.views"
   :aliases {"str" "clojure.string"
             "lib" "some.lib"
             "util" "app.util"
             "M" "some.lib"}
   :refers {"helper" "app.util"
            "subscribe" "re-frame.core"
            "lower-case" "clojure.string"
            "trim" "clojure.string"}})

(defn- parse
  "Walk `lines` the way the parser walks a file, and return the group's result map."
  ([lines] (parse idioms/group lines))
  ([rule-group lines] (parse rule-group ns-info lines))
  ([rule-group file-ns-info lines] (parse rule-group file-ns-info "views.cljs" lines))
  ([rule-group file-ns-info file lines]
   (let [{:keys [handle-list]} (group/parse-handlers rule-group)
         declarations (binding [parser/*file-memo* (java.util.HashMap.)]
                        (loop [loc (z/of-string (str/join "\n" lines))
                               found []]
                          (if (z/end? loc)
                            found
                            (recur (z/next loc)
                                   (if (#{:list :fn} (z/tag loc))
                                     (into found (:decls (handle-list loc file-ns-info file)))
                                     found)))))]
     (group/analyze rule-group {:declarations declarations}))))

(defn- rewrites
  ([lines] (rewrites idioms/group lines))
  ([rule-group lines] (mapv :rewrite (:nested-call-chain (parse rule-group lines)))))

(deftest chain-of-three-core-calls-is-flagged
  (is (= ["(-> xs distinct sort vec)"] (rewrites ["(vec (sort (distinct xs)))"]))))

(deftest chain-of-two-calls-is-left-alone
  (is (empty? (rewrites ["(vec (sort xs))"]))))

(deftest keyword-interop-and-string-heads-count
  (is (= ["(-> state :value first :text)"
          "(-> props .-table .getFilteredRowModel .-rows)"
          "(-> e .-target .-textContent str/trim)"
          "(-> xs first str java.util.UUID/fromString)"
          "(-> options clj->js Auth0Client. js/Promise.resolve)"
          "(-> xs distinct sort clojure.core/vec)"]
         (rewrites ["(:text (first (:value state)))"
                    "(.-rows (.getFilteredRowModel (.-table props)))"
                    "(str/trim (.-textContent (.-target e)))"
                    "(java.util.UUID/fromString (str (first xs)))"
                    "(js/Promise.resolve (Auth0Client. (clj->js options)))"
                    "(clojure.core/vec (sort (distinct xs)))"]))))

(deftest project-function-counts-and-project-macro-does-not
  (is (= ["(-> x prepare prepare prepare)"]
         (rewrites ["(defn prepare [x] x)"
                    "(defmacro wrap [x] x)"
                    "(prepare (prepare (prepare x)))"
                    "(wrap (wrap (wrap x)))"]))))

(deftest project-definition-shadowing-core-decides
  (is (empty? (rewrites ["(defmacro first [x] x)"
                         "(first (vec (sort xs)))"]))
      "a namespace's own first is a macro, so only vec and sort are left"))

(deftest def-like-call-inside-a-body-defines-nothing
  (is (= ["(-> xs first first first)"]
         (rewrites ["(defn view [] (default-value first))"
                    "(first (first (first xs)))"]))))

(deftest unknown-and-library-heads-end-chain
  (doseq [[line description] [["(f (g (h x)))" "a local or an undefined name may be a macro"]
                              ["(lib/f (lib/g (lib/h x)))" "a library the scan cannot read may define a macro"]
                              ["(some.lib/f (some.lib/g (some.lib/h x)))" "a lower-case qualifier is a namespace, not a class"]
                              ["(M/f (M/g (M/h x)))" "a capitalized alias is still an alias, not a class"]
                              ["(subscribe (subscribe (subscribe x)))" "a referred library var is a library var"]
                              ["(helper (helper (helper x)))" "a referred project var counts only once its defn is seen"]]]
    (is (empty? (rewrites [line]))
        description)))

(deftest referred-string-function-counts
  (is (= ["(-> x trim trim lower-case)"] (rewrites ["(lower-case (trim (trim x)))"]))))

(deftest multimethod-counts-and-its-methods-define-nothing
  (is (= ["(-> x prepare prepare prepare)" "(-> x render render render)"]
         (rewrites ["(defmulti prepare identity)"
                    "(defmethod prepare :a [x] x)"
                    "(defn render [x] x)"
                    "(defmethod util/render :b [x] x)"
                    "(prepare (prepare (prepare x)))"
                    "(render (render (render x)))"]))))

(deftest var-defined-as-a-macro-anywhere-does-not-count
  (is (empty? (rewrites ["(defmacro twice [x] x)"
                         "(defn twice [x] x)"
                         "(twice (twice (twice x)))"]))
      "a .clj macro and a .cljs function of one name read together, in either order"))

(deftest comment-or-discard-in-place-of-the-argument-is-not-a-call
  (is (empty? (rewrites ["(defn f [] (reset-all! ; clears everything"
                         "))"
                         "(vec (sort (distinct #_xs)))"]))))

(deftest rewrite-keeps-the-starting-value-as-written
  (let [[spaced commented spanning] (:nested-call-chain
                                     (parse ["(vec (sort (distinct (str/split \"a  ( b\" #\"  \"))))"
                                             "(vec (sort (distinct (concat a ; why"
                                             "                             b))))"
                                             "(vec (sort (distinct (f a"
                                             "                        b))))"]))]
    (is (= "(-> (str/split \"a  ( b\" #\"  \") distinct sort vec)" (:rewrite spaced))
        "strings and regexes keep their spaces")
    (is (str/includes? (:hint spaced) "\"a  ( b\"")
        "the hint shows the same text")
    (is (str/includes? (:rewrite commented) "; why\n")
        "a comment keeps the line break that ends it")
    (is (str/includes? (:hint spanning) "(-> ... distinct sort vec)")
        "a starting value spanning lines is not squeezed onto the hint's one line")))

(deftest data-last-call-threads-with-thread-last
  (is (= ["(->> xs (map g) (filter f) set)"
          "(->> m keys (map name) (str/join \", \"))"]
         (rewrites ["(set (filter f (map g xs)))"
                    "(str/join \", \" (map name (keys m)))"]))))

(deftest vec-that-mapv-or-filterv-builds-is-not-a-step
  (is (empty? (rewrites ["(vec (filter f (map g xs)))"
                         "#(vec (map g (filter f %)))"]))
      "vec-of-map-filter asks for filterv or mapv, leaving two calls")
  (is (= ["(->> xs distinct (map g) (filter f))"
          "(->> xs distinct sort (map f))"]
         (rewrites ["(vec (filter f (map g (distinct xs))))"
                    "(count (vec (map f (sort (distinct xs)))))"]))
      "chain below vec is threaded without it"))

(deftest vec-that-vec-of-map-filter-leaves-alone-is-a-step
  (is (= ["(->> xs (map h) (filter g) vec)"]
         (rewrites ["(let [filterv f] (vec (filter g (map h xs))))"]))
      "local filterv is no core filterv")
  (is (= ["(->> xs (map h) (filter g) vec)"]
         (rewrites ["(defn filterv [p xs] xs)"
                    "(vec (filter g (map h xs)))"]))
      "namespace's own filterv is no core filterv"))

(deftest data-first-call-threads-with-thread-first
  (is (= ["(-> m (get-in [:a]) first (select-keys [:b]))"
          "(-> document .createParagraph .createRun (.setText text))"]
         (rewrites ["(select-keys (first (get-in m [:a])) [:b])"
                    "(.setText (.createRun (.createParagraph document)) text)"]))))

(deftest call-outside-the-data-slot-ends-chain
  (is (= ["(-> ks distinct sort vec)"] (rewrites ["(get-in db (vec (sort (distinct ks))))"]))
      "the nested call is the path, not the map get-in reads")
  (is (empty? (rewrites ["(vec (sort (map f xs ys)))"
                         "(vec (distinct (map f)))"
                         "(vec (sort (js/Math.max (count xs) 1)))"]))
      "two collections, a transducer, and a host call that is not a method have no data slot"))

(deftest transducer-argument-is-not-the-data
  (is (= ["(->> xs distinct sort (into [] (map f)))"] (rewrites ["(into [] (map f) (sort (distinct xs)))"]))))

(deftest change-of-direction-reports-the-longest-part-once
  (is (= ["(->> xs (remove h) (filter g) (map f) sort first)"]
         (rewrites ["(get (first (sort (map f (filter g (remove h xs))))) :k)"]))
      "one-argument steps at the turn join the part below, and the part above is too short")
  (is (= ["(-> m (get-in [:a]) (assoc :b 1) (dissoc :c))"]
         (rewrites ["(map f (dissoc (assoc (get-in m [:a]) :b 1) :c))"]))
      "only the longer part is reported, so two threads are never suggested for one form")
  (is (= ["(->> xs (map h) (filter g) sort vec)"]
         (rewrites ["(select-keys (dissoc (assoc (vec (sort (filter g (map h xs)))) :a 1) :b) [:c])"]))
      "the longer part wins wherever it sits")
  (is (= ["(->> xs (map h) (filter g) set)"]
         (rewrites ["(get (disj (conj (set (filter g (map h xs))) :a) :b) :c)"]))
      "on a tie the innermost part wins")
  (is (= ["(->> (get-in db [:plan :phases]) count range (mapv f))"
          "(->> (get m :items) keys (reduce max 0) inc)"]
         (rewrites ["(mapv f (range (count (get-in db [:plan :phases]))))"
                    "(inc (reduce max 0 (keys (get m :items))))"]))
      "one-argument steps at the turn join the ->> part above, leaving the -> part as its starting value")
  (is (= ["(-> doc .-body (.querySelectorAll sel) array-seq)"]
         (rewrites ["(mapv f (array-seq (.querySelectorAll (.-body doc) sel)))"]))
      "they join the part below when only that makes a part long enough")
  (is (= ["(-> m (get-in [:a]) first (dissoc :b))"
          "(-> m (get :items) sort vec)"]
         (rewrites ["(dissoc (first (get-in m [:a])) :b)"
                    "(vec (sort (get m :items)))"]))
      "with no ->> part above, they stay in the -> part, in place"))

(deftest range-of-one-argument-is-a-step
  (is (= ["(->> xs count range (mapv f))"
          "(->> xs count range (reduce g init))"]
         (rewrites ["(mapv f (range (count xs)))"
                    "(reduce g init (range (count xs)))"])))
  (is (empty? (rewrites ["(mapv f (range 1 (count xs)))"]))
      "a range with a start has no data slot"))

(deftest predicate-at-the-top-is-not-counted
  (is (empty? (rewrites ["(contains? (set (map :id xs)) id)"
                         "(pos? (count (filter f xs)))"
                         "(some #{x} (map f (vals m)))"])))
  (is (= ["(->> xs (filter f) (map :id) set)"]
         (rewrites ["(contains? (set (map :id (filter f xs))) id)"]))
      "the part below the predicate still counts"))

(deftest local-named-like-core-gets-no-data-slot
  (is (empty? (rewrites ["(defn f [{:keys [filter]}] (set (filter g (map h xs))))"
                         "(let [update (fn [m k v] m)] (count (update (vec (sort xs)) :a inc)))"
                         "(letfn [(merge [a b] a)] (count (merge (vec (sort xs)) b)))"]))
      "a destructured, let-bound or letfn-bound name is a local")
  (is (= ["(->> xs (filter g) (map h) set)"]
         (rewrites ["(defn f [filtered] (set (map h (filter g xs))))"]))
      "a local with a different name changes nothing")
  (is (empty? (rewrites ["(for [x xs :let [filter f]] (set (filter g (map h x))))"]))
      "a :let modifier binds too")
  (is (= ["(->> a (map h) (filter g) set)"]
         (rewrites ["(let [a (filter f xs)] (set (filter g (map h a))))"]))
      "a name used in a binding's value is not bound by it")
  (is (= ["(->> xs (filter g) (map h) set)" "(->> ys (map f) distinct sort vec)"]
         (rewrites ["(defn view [x] [:div (filter x)] (set (map h (filter g xs))))"
                    "(defn build [x] (let [a (conj x 1)] (vec (sort (distinct (map f ys))))))"]))
      "a vector in a body and a let below are not parameter lists")
  (is (empty? (rewrites ["(defn many ([filter] (set (filter g (map h xs)))) ([a b] a))"
                         "(defmethod render :x [filter] (set (filter g (map h xs))))"
                         "(defmethod render [:a :b] [filter] (set (filter g (map h xs))))"]))
      "each arity's parameters, and a method's after its dispatch value, are read"))

(deftest member-access-macro-is-not-a-method
  (is (= ["(-> xs distinct sort vec)"] (rewrites ["(.. (vec (sort (distinct xs))) getA getB)"]))))

(deftest quoted-and-tagged-literals-stay-the-starting-value
  (is (empty? (rewrites ["(vec (sort (distinct '(3 1 2))))"
                         "(vec (sort (distinct #js [1 2])))"]))))

(deftest collection-literal-starts-a-thread-last
  (is (= ["(->> [3 1 2] (map inc) sort vec)"
          "(->> '(3 1 2) (map inc) sort vec)"]
         (rewrites ["(vec (sort (map inc [3 1 2])))"
                    "(vec (sort (map inc '(3 1 2))))"]))))

(deftest finding-names-the-operator-it-suggests
  (is (= ['->> '->]
         (map :kw (:nested-call-chain (parse ["(set (filter f (map g xs)))"
                                              "(vec (sort (distinct xs)))"]))))))

(deftest call-of-more-arguments-counts-only-for-a-known-slot
  (is (= ["(-> xs distinct sort first)"]
         (rewrites ["(defn pick [m k] (get m k))"
                    "(pick (first (sort (distinct xs))) :a)"]))
      "a project function's data slot is not known")
  (is (empty? (rewrites ["(defn map [f xs] xs)"
                         "(set (map f (filter g xs)))"]))
      "a namespace's own map is not core map"))

(deftest long-arguments-are-shortened-in-the-hint
  (let [finding (first (:nested-call-chain
                        (parse ["(set (filter some-very-long-predicate-name-that-goes-past-the-limit (map g xs)))"])))]
    (is (str/includes? (:hint finding) "(filter ...)"))
    (is (str/includes? (:rewrite finding) "some-very-long-predicate-name-that-goes-past-the-limit"))))

(deftest wrapper-below-a-macro-is-not-counted
  (is (empty? (rewrites ["(is (nil? (:id (first xs))))"]))
      "is ends the chain, and nil? still tops what would be threaded")
  (is (= ["(-> xs distinct sort vec)"] (rewrites ["(lib/m (seq (vec (sort (distinct xs)))))"]))))

(deftest wrapper-around-chain-is-not-counted
  (is (empty? (rewrites ["(not (str/blank? (:description m)))"]))
      "not leaves two calls")
  (is (= ["(-> xs distinct sort vec)"] (rewrites ["(not (vec (sort (distinct xs))))"]))
      "the chain inside the wrapper is still reported, without it"))

(deftest call-on-literal-stays-the-starting-value
  (is (empty? (rewrites ["(defn request-to [path] path)"
                         "(:question (:params (request-to \"/qa\")))"
                         "(dec (dec (count \"_unstem\")))"
                         "(:id (first (vals {:a 1})))"
                         "(:id (first (first [:plan :items])))"]))
      "two steps are left above the call")
  (is (= ["(-> (str/lower-case \"A\") str/trim keyword name)"]
         (rewrites ["(name (keyword (str/trim (str/lower-case \"A\"))))"]))))

(deftest threaded-step-takes-an-argument-it-does-not-show
  (is (empty? (rewrites ["(doto cell (.setCellValue (double (inc row-idx))))"
                         "(-> x (vec (sort (distinct ys))))"])))
  (is (= ["(-> xs distinct sort vec)"] (rewrites ["(-> (vec (sort (distinct xs))) count)"]))
      "the first argument of a thread is not a step")
  (is (= ["(-> $ distinct sort vec)"] (rewrites ["(as-> x $ (vec (sort (distinct $))))"]))
      "an as-> step writes its argument out")
  (is (= ["(-> xs seq next rest)"] (rewrites ["(cond-> m (empty? (rest (next (seq xs)))) (vec (sort (distinct ys))))"]))
      "a cond-> test is not threaded, and its step is")
  (is (= ["(-> xs next rest count)"] (rewrites ["(cond-> m a? inc (count (rest (next xs))) dec)"]))
      "every test is read, not only the first"))

(deftest function-literal-chain-is-flagged
  (is (= ["#(-> % distinct sort vec)" "#(-> % distinct sort vec)"]
         (rewrites ["#(vec (sort (distinct %)))"
                    "(g #(vec (sort (distinct %))))"]))))

(deftest reader-conditional-list-is-not-a-call
  (is (= ["(-> xs distinct sort vec)"] (rewrites ["#?(:clj (vec (sort (distinct xs))))"]))))

(deftest comment-or-discard-in-chain-ends-it
  (is (empty? (rewrites ["(vec (sort ; why"
                         "           (distinct xs)))"
                         "(vec (sort #_old (distinct xs)))"]))))

(deftest unevaluated-forms-are-left-alone
  (is (empty? (rewrites ["'(vec (sort (distinct xs)))"
                         "`(vec (sort (distinct xs)))"
                         "(quote (vec (sort (distinct xs))))"
                         "(comment (vec (sort (distinct xs))))"]))))

(deftest only-longest-chain-is-reported
  (is (= ["(-> xs vec vec vec vec)"] (rewrites ["(vec (vec (vec (vec xs))))"]))))

(deftest min-calls-is-configurable
  (is (= ["(-> xs sort vec)"] (rewrites (idioms/make-group {:min-calls 2}) ["(vec (sort xs))"])))
  (doseq [written [1 "3" nil]]
    (is (empty? (rewrites (idioms/make-group {:min-calls written}) ["(vec (sort xs))"]))
        (str (pr-str written) " is not a usable minimum, so the default of 3 applies"))))

(deftest finding-names-its-definition-and-shortens-its-hint
  (let [finding (first (:nested-call-chain
                        (parse ["(defn view []"
                                "  (vec (sort (distinct (concat a-collection-with-a-very-long-name and-another-one)))))"])))]
    (is (= "view" (:test finding)))
    (is (= 2 (:row finding)))
    (is (str/ends-with? (:hint finding) "... distinct sort vec)")
        "a long seed is shortened in the hint")
    (is (str/includes? (:rewrite finding) "and-another-one")
        "the rewrite carries the seed in full")))

(deftest identity-separates-chains-differing-past-their-start
  (let [found (:nested-call-chain
               (parse ["(defn view []"
                       "  [(str/lower-case (str/trim (name (:some-long-keyword-name entity-aaaaaaa))))"
                       "   (str/lower-case (str/trim (name (:some-long-keyword-name entity-bbbbbbb))))])"]))]
    (is (= 2 (->> found (map #(baseline/issue->identity :nested-call-chain %)) set count)))))

(deftest suggestion-names-the-configured-minimum
  (is (str/starts-with? (:nested-call-chain (group/suggestions (idioms/make-group {:min-calls 2}))) "2 or more")))

(deftest identity-reads-back-from-edn
  (let [finding (first (:nested-call-chain (parse ["(vec (sort (distinct xs)))"])))
        identity (baseline/issue->identity :nested-call-chain finding)]
    (is (= identity (edn/read-string (pr-str identity))))))

(defn- else-nils
  ([lines] (else-nils ns-info lines))
  ([file-ns-info lines]
   (mapv :form (:cond-else-nil (parse idioms/group file-ns-info lines)))))

(deftest cond-closing-on-else-nil-is-flagged
  (is (= ["(cond (pos? n) :up :else nil)"
          "(cond (pos? n) :up true nil)"
          "(cond (pos? n) :up :default nil)"
          "(clojure.core/cond (pos? n) :up :else nil)"
          "(cond (pos? n) :up ...1 more... :else nil)"
          "#(cond (pos? %) :up :else nil)"
          "(cond (pos? n) :up :else nil)"
          "(cond (pos? n) :up :else nil)"]
         (else-nils ["(cond (pos? n) :up :else nil)"
                     "(cond (pos? n) :up true nil)"
                     "(cond (pos? n) :up :default nil)"
                     "(clojure.core/cond (pos? n) :up :else nil)"
                     "(cond (pos? n) :up\n      (neg? n) :down\n      :else nil)"
                     "#(cond (pos? %) :up :else nil)"
                     "(cond (pos? n) :up\n      ;; falls through\n      :else nil)"
                     "(cond (pos? n) :up #_(neg? n) :else nil)"]))))

(deftest else-nil-form-keeps-what-tells-two-apart
  (is (= ["(cond (= mode :search) ... ...2 more... :else nil)"
          "(cond (= mode :search) [smart-filters-toolbar] :else nil)"]
         (else-nils ["(cond (= mode :search) (let [props {:disabled true}]\n (toolbar props))\n a :a\n b :b\n :else nil)"
                     "(cond (= mode :search) [smart-filters-toolbar] :else nil)"]))
      "a value too long to show is left out, and the clauses between are counted"))

(deftest else-nil-form-leaves-out-a-first-value-one-line-would-misquote
  (is (= ["(cond (pos? n) ... :else nil)"]
         (else-nils ["(cond (pos? n) (str \"up\" ; why\n n) :else nil)"]))))

(deftest else-nil-form-survives-wrapping-first-value
  (is (= ["(cond (pos? n) (str \"up \" n) :else nil)"
          "(cond (pos? n) (str \"up \" n) :else nil)"]
         (else-nils ["(cond (pos? n) (str \"up \" n) :else nil)"
                     "(cond (pos? n) (str \"up \"\n                   n)\n      :else nil)"]))))

(deftest else-nil-finding-names-the-clause-and-where-it-is
  (let [[finding] (:cond-else-nil (parse ["(defn sign [n]" "  (cond (pos? n) :up :default nil))"]))]
    (is (= {:kw 'cond
            :type :cond-else-nil
            :file "views.cljs"
            :row 2
            :col 3
            :test "sign"
            :hint "Drop the :default nil clause: a cond no clause matches returns nil"}
           (dissoc finding :form)))))

(deftest cond-with-a-real-default-is-left-alone
  (is (empty? (else-nils ["(cond (pos? n) :up :else :flat)"
                          "(cond (pos? n) :up :else (nil-default))"
                          "(cond (pos? n) :up flag nil)"
                          "(cond :else nil)"
                          "(cond (pos? n) :up :else nil :odd)"
                          "(cond (pos? n) :up (neg? n) :else nil)"
                          "(cond (pos? n) :up #?(:clj :else) nil)"
                          "(cond (pos? n) :up :else #?(:clj nil))"]))))

(deftest empty-list-is-left-alone
  (is (empty? (else-nils ["()" "#()" "[()]"]))))

(deftest unreadable-last-clause-is-left-alone
  (is (empty? (else-nils ["(cond (pos? n) :up ^:m :else nil)"
                          "(cond (pos? n) :up :else ^:m nil)"]))))

(deftest condp-and-case-are-left-alone
  (is (empty? (else-nils ["(condp = n 1 :one nil)"
                          "(case n 1 :one :else nil)"]))))

(deftest cond-from-a-library-is-left-alone
  (is (empty? (else-nils ["(lib/cond (pos? n) :up :else nil)"])))
  (is (empty? (else-nils (assoc ns-info :refers {"cond" "better-cond.core"})
                         ["(cond (pos? n) :up :else nil)"]))))

(deftest cond-through-an-alias-to-core-is-flagged
  (is (= ["(c/cond (pos? n) :up :else nil)"]
         (else-nils (assoc ns-info :aliases {"c" "cljs.core"})
                    ["(c/cond (pos? n) :up :else nil)"]))))

(deftest cond-the-ns-form-may-shadow-is-left-alone
  (is (empty? (else-nils (assoc ns-info :shadowed-core #{"cond"})
                         ["(cond (pos? n) :up :else nil)"])))
  (is (empty? (else-nils (assoc ns-info :shadowed-core :all)
                         ["(cond (pos? n) :up :else nil)"])))
  (is (= ["(clojure.core/cond (pos? n) :up :else nil)"]
         (else-nils (assoc ns-info :shadowed-core :all)
                    ["(clojure.core/cond (pos? n) :up :else nil)"]))
      "qualified cond is core's whatever the ns form shadows"))

(deftest locally-bound-cond-is-left-alone
  (is (empty? (else-nils ["(let [cond pick] (cond (pos? n) :up :else nil))"
                          "(defn f [{:keys [:cond]}] (cond (pos? n) :up :else nil))"
                          "(defn f [{:keys [opts/cond]}] (cond (pos? n) :up :else nil))"
                          "(fn cond [n] (cond (pos? n) :up :else nil))"
                          "(defrecord R [cond] Object (toString [_] (cond 1 :up :else nil)))"
                          "(reify P (pick [_ cond] (cond 1 :up :else nil)))"
                          "(reify P (pick ([_] 1) ([_ cond] (cond 1 :up :else nil))))"]))))

(deftest local-from-destructuring-is-left-alone
  (is (empty? (else-nils ["(defn f [{:keys [:cond]}] (cond (pos? n) :up :else nil))"
                          "(defn f [{:app/keys [cond]}] (cond (pos? n) :up :else nil))"
                          "(defn f [{:syms [app/cond]}] (cond (pos? n) :up :else nil))"
                          "(defn f [{cond :c}] (cond (pos? n) :up :else nil))"
                          "(defn f [#:app{:keys [cond]}] (cond (pos? n) :up :else nil))"
                          "(with-local-vars [cond 1] (cond (pos? n) :up :else nil))"]))))

(deftest name-outside-what-binds-binds-nothing
  (is (= ["(->> xs first vals (map inc) (filter even?))"
          "(->> xs first vals (map inc) (filter even?))"
          "(->> xs first vals (map inc) (filter even?))"]
         (rewrites ["(defn g [{f :filter}] (filter even? (map inc (vals (first xs)))))"
                    "(defn k [x :- [:map [:filter :int]]] (filter even? (map inc (vals (first xs)))))"
                    "(defn s [x :- schema/filter] (filter even? (map inc (vals (first xs)))))"]))))

(deftest qualified-cond-under-a-local-cond-is-flagged
  (is (= ["(clojure.core/cond (pos? n) :up :else nil)"]
         (else-nils ["(let [cond pick] (clojure.core/cond (pos? n) :up :else nil))"]))))

(deftest list-named-cond-that-is-no-call-is-left-alone
  (is (empty? (else-nils ["(reify ICond (cond [this] a :else nil))"
                          "(extend-protocol ICond String (cond [this] a :else nil))"
                          "(.. o (cond a b :else nil))"
                          "(. o (cond a b :else nil))"
                          "(case x (cond a b :else nil) :hit :miss)"
                          "(deftype T [] P (cond [_ a] a :else nil))"
                          "(defrecord R [] P (cond [_ a] a :else nil))"
                          "(extend-type T P (cond [_ a] a :else nil))"
                          "(proxy [Base] [] (cond [a] a :else nil))"
                          "(specify o P (cond [_ a] a :else nil))"
                          "(specify! o P (cond [_ a] a :else nil))"
                          "(definterface I (cond [a b] :else nil))"
                          "(defprotocol P (cond [a b] :else nil))"]))))

(deftest wrapped-list-named-cond-that-is-no-call-is-left-alone
  (is (empty? (else-nils ["(reify P ^:foo (cond [_ a] a :else nil))"
                          "(reify P #?(:cljs (cond [_ a] a :else nil)))"
                          "(.. o ^:m (cond a b :else nil))"
                          "(case x #?(:clj (cond a b :else nil)) :hit :miss)"]))))

(deftest cond-as-a-case-result-or-member-target-is-flagged
  (is (= ["(cond a b :else nil)"
          "(cond a b :else nil)"
          "(cond a b :else nil)"]
         (else-nils ["(case x 1 (cond a b :else nil))"
                     "(case x 1 :one (cond a b :else nil))"
                     "(.. (cond a b :else nil) toString)"]))))

(deftest cond-the-namespace-defines-is-left-alone
  (is (empty? (else-nils ["(defmacro cond [& clauses] clauses)"
                          "(cond (pos? n) :up :else nil)"]))))

(deftest unevaluated-cond-is-left-alone
  (is (empty? (else-nils ["'(cond (pos? n) :up :else nil)"
                          "(comment (cond (pos? n) :up :else nil))"
                          "#_(cond (pos? n) :up :else nil)"]))))

(defn- negated-tests
  ([lines] (negated-tests ns-info lines))
  ([file-ns-info lines]
   (mapv :form (:negated-test (parse idioms/group file-ns-info lines)))))

(deftest if-or-when-testing-not-is-flagged
  (is (= ["(if (not ready?) :wait :go)"
          "(if (not ready?) :wait)"
          "(when (not ready?) (log) (retry))"
          "(when (not ready?) (log) (retry) ...1 more...)"
          "(clojure.core/when (clojure.core/not ready?) :wait)"
          "#(when (not %) :wait)"
          "(if (not #_x (seq xs)) :empty :full)"]
         (negated-tests ["(if (not ready?) :wait :go)"
                         "(if (not ready?) :wait)"
                         "(when (not ready?)\n  (log)\n  (retry))"
                         "(when (not ready?) (log) (retry) (done))"
                         "(clojure.core/when (clojure.core/not ready?) :wait)"
                         "#(when (not %) :wait)"
                         "(if ;; why\n (not #_x (seq xs)) :empty :full)"])))
  (is (= ["(if (not x) :a :b)"]
         (negated-tests ["(if #_y (not x) :a :b)"]))
      "a discarded form before the test is no test"))

(deftest negated-test-finding-names-the-fold-and-where-it-is
  (let [[finding] (:negated-test (parse ["(defn f [x]" "  (when (not x) :wait))"]))]
    (is (= {:kw 'when
            :type :negated-test
            :file "views.cljs"
            :row 2
            :col 3
            :test "f"
            :hint "Write (when-not x ...)"}
           (dissoc finding :form)))))

(deftest negated-test-hint-leaves-out-a-long-test
  (is (= ["Write (when-not ... ...)"]
         (mapv :hint (:negated-test (parse ["(when (not (contains? selected-document-ids document-id)) :a)"]))))))

(deftest negated-test-form-leaves-out-a-long-branch
  (is (= ["(if (not ready?) ... :go)"]
         (negated-tests ["(if (not ready?)\n  (let [attempts (count retries)]\n    (inc attempts))\n  :go)"]))))

(deftest negated-test-form-leaves-out-a-branch-one-line-would-misquote
  (is (= ["(if (not ready?) ... :go)"
          "(if (not ready?) ... :go)"]
         (negated-tests ["(if (not ready?)\n  (let [a 1] ; why\n    (inc a))\n  :go)"
                         "(if (not ready?)\n  (str \"line one\nline two\")\n  :go)"]))
      "a comment or a string spanning lines")
  (is (= ["(if (not ready?) ... :go)"
          "(if (not ready?) ... :go)"
          "(if (not ready?) ... :go)"]
         (negated-tests [(str "(if (not ready?) (str \"a\" \"" (apply str (repeat 35 " ")) "\" b) :go)")
                         "(if (not ready?) (str \"( a\") :go)"
                         "(if (not ready?) (re-find #\"a  b\" s) :go)"]))
      "a string or regex whose spaces one line would change")
  (is (= ["(if (not ready?) ... :go)"]
         (negated-tests ["(if (not ready?) (str \\( n) :go)"]))
      "a bracket character, whose space one line would drop"))

(deftest negated-test-form-survives-wrapping-a-branch
  (is (= ["(if (not ready?) (let [a 1] (inc a)) :go)"
          "(if (not ready?) (let [a 1] (inc a)) :go)"]
         (negated-tests ["(if (not ready?) (let [a 1] (inc a)) :go)"
                         "(if (not ready?)\n  (let [a 1]\n    (inc a))\n  :go)"]))))

(deftest test-that-is-no-single-not-is-left-alone
  (is (empty? (negated-tests ["(if (not= a b) :x :y)"
                              "(if (not a b) :x :y)"
                              "(if (not) :x :y)"
                              "(if not :x :y)"
                              "(if ready? :x :y)"
                              "(when-not (not ready?) :x)"
                              "(if-not (not ready?) :x)"
                              "(when)"]))))

(deftest if-of-wrong-arity-is-left-alone
  (is (empty? (negated-tests ["(if (not ready?))"
                              "(if (not ready?) :a :b :c)"]))))

(deftest not-holding-a-reader-conditional-is-left-alone
  (is (empty? (negated-tests ["(when (not #?(:clj x)) :a)"
                              "(when (not #?@(:clj [x])) :a)"]))))

(deftest threaded-if-or-when-is-left-alone
  (is (empty? (negated-tests ["(-> v (when (not ready?)))"
                              "(cond-> m flag (if (not ready?) :a))"
                              "(doto o (when (not ready?) :a))"]))))

(deftest if-or-when-threaded-through-a-nested-or-wrapped-step-is-left-alone
  (is (empty? (negated-tests ["(-> m (cond-> flag (if (not x) :a)))"
                              "(-> v (doto (when (not x) :a)))"
                              "(-> v (some-> (when (not x))))"
                              "(-> v (-> (when (not x))))"
                              "(cond-> m true (-> (when (not x))))"
                              "(-> v ^:m (when (not ready?)))"
                              "(-> v #?(:cljs (when (not ready?))))"
                              "(-> x #?@(:clj [(when (not x))]))"]))))

(deftest if-or-when-that-a-thread-only-starts-from-is-flagged
  (is (= ["(when (not x) :a)"
          "(when (not x) :a)"
          "(when (not x) :a)"
          "(when (not x) :a)"]
         (negated-tests ["(->> m (-> (when (not x) :a)))"
                         "(-> (when (not x) :a) f)"
                         "(-> (-> (when (not x) :a)) f)"
                         "(f #?(:clj [(when (not x) :a)]))"]))))

(deftest chain-in-a-nested-or-wrapped-step-is-left-alone
  (is (empty? (rewrites ["(-> m (-> (vec (sort (distinct xs)))))"
                         "(-> m ^:m (vec (sort (distinct xs))))"
                         "(-> m #?(:cljs (vec (sort (distinct xs)))))"]))))

(deftest not-or-fold-that-is-not-core-is-left-alone
  (is (empty? (negated-tests ["(lib/when (not ready?) :a)"
                              "(when (lib/not ready?) :a)"
                              "(let [not some?] (when (not ready?) :a))"
                              "(let [when-not f] (when (not ready?) :a))"
                              "(let [when f] (when (not ready?) :a))"])))
  (is (empty? (negated-tests (assoc ns-info :shadowed-core #{"when-not"})
                             ["(when (not ready?) :a)"]))
      "a when-not the ns form may take from elsewhere is no fold to ask for")
  (is (empty? (negated-tests (assoc ns-info :shadowed-core #{"not"})
                             ["(when (not ready?) :a)"]))))

(deftest fold-or-not-the-namespace-defines-is-left-alone
  (is (empty? (negated-tests ["(defmacro when-not [& body] body)"
                              "(when (not ready?) :a)"])))
  (is (empty? (negated-tests ["(defn not [x] x)"
                              "(when (not ready?) :a)"])))
  (is (empty? (negated-tests ["(defmacro when [test & body] body)"
                              "(when (not ready?) :a)"]))))

(deftest unevaluated-or-no-call-is-left-alone
  (is (empty? (negated-tests ["'(when (not ready?) :a)"
                              "(comment (when (not ready?) :a))"
                              "(case k (when (not x) :a) :hit :miss)"
                              "(. o (when (not x) :a))"
                              "(.. o (when (not x) :a))"]))))

(deftest local-from-other-binding-forms-is-left-alone
  (is (empty? (negated-tests ["(defui panel [{:keys [when]}] (when (not ready?) :a))"
                              "(rum/defc panel [not] (when (not ready?) :a))"
                              "(areduce xs i not 0 (if (not x) 1 2))"
                              "(amap xs i not (if (not x) 1 2))"
                              "(let [not some? ;; why\n ] (when (not ready?) :a))"
                              "(let [#_x not some?] (when (not ready?) :a))"
                              "(let ;; why\n [not some?] (when (not ready?) :a))"
                              "(letfn [(step [not x] (when (not x) :a))] (step f 1))"
                              "(this-as not (when (not ready?) :a))"
                              "(are [not x] (when (not x) :a) f 1)"
                              "(-> x (as-> not (when (not ready?) :a)))"]))))

(deftest if-or-when-in-a-thread-written-as-a-fn-literal-is-left-alone
  (is (empty? (negated-tests ["(map #(-> % (when (not y) 1)) xs)"
                              "(map #(cond-> % t (if (not y) 1 2)) xs)"]))))

(defn- into-empties
  ([lines] (into-empties ns-info lines))
  ([file-ns-info lines]
   (mapv :form (:into-empty (parse idioms/group file-ns-info lines)))))

(deftest into-empty-set-from-a-fresh-collection-is-flagged
  (is (= ["(into #{} (map :id rows))"
          "(into #{} (keys m))"
          "(clojure.core/into #{} (concat a b))"
          "#(into #{} (map :id %))"
          "(into #{} [1 2])"
          "(into #{} #{1 2})"]
         (into-empties ["(into #{} (map :id rows))"
                        "(into #{} (keys m))"
                        "(clojure.core/into #{} (concat a b))"
                        "#(into #{} (map :id %))"
                        "(into #{} [1 2])"
                        "(into #{} #{1 2})"]))))

(deftest into-empty-set-from-what-may-be-a-set-or-reducible-is-left-alone
  (is (empty? (into-empties ["(into #{} ids)"
                             "(into #{} (sorted-set 3 1 2))"
                             "(into #{} (r/map inc xs))"
                             "(into #{} (set xs))"
                             "(into #{} (conj s 1))"
                             "(into #{} (merge s))"
                             "(into #{} (.getArray v))"
                             "(into #{} #?(:clj xs))"
                             "(into #{} #?@(:clj [(map inc) xs] :cljs [xs]))"]))))

(deftest into-empty-vector-from-what-is-no-array-is-flagged
  (is (= ["(into [] (map :id rows))"
          "(into [] (keys m))"
          "(into [] (clojure.core/filter odd? xs))"
          "(into [] [1 2])"
          "(into [] {:a 1})"
          "(into [] '(1 2))"
          "(into [] (concat a b))"
          "(into [] #{1 2})"]
         (into-empties ["(into [] (map :id rows))"
                        "(into [] (keys m))"
                        "(into [] (clojure.core/filter odd? xs))"
                        "(into [] [1 2])"
                        "(into [] {:a 1})"
                        "(into [] '(1 2))"
                        "(into [] (concat a b))"
                        "(into [] #{1 2})"]))))

(deftest into-empty-vector-from-what-may-be-an-array-is-left-alone
  (is (empty? (into-empties ["(into [] ids)"
                             "(into [] (.getArray v))"
                             "(into [] (js/Object.keys o))"
                             "(into [] (to-array xs))"
                             "(into [] (lib/map f xs))"
                             "(into [] (helper xs))"
                             "(into [] (vec arr))"
                             "(into [] (conj arr))"
                             "(into [] (merge arr))"
                             "(into [] (conj (subvec v 1) 4))"
                             "(into [] #(f %))"
                             "(into [] ())"]))))

(deftest into-empty-finding-names-the-builder-and-where-it-is
  (let [[finding] (:into-empty (parse ["(defn f [rows]" "  (into #{} (map :id rows)))"]))]
    (is (= {:kw 'into
            :type :into-empty
            :form "(into #{} (map :id rows))"
            :file "views.cljs"
            :row 2
            :col 3
            :test "f"
            :hint "Write (set (map :id rows))"}
           finding))))

(deftest into-empty-vector-from-map-or-filter-asks-for-mapv-or-filterv
  (is (= [["(into [] (map inc xs))" "Write (mapv inc xs)"]
          ["(into [] (filter odd? xs))" "Write (filterv odd? xs)"]
          ["(into [] (map + xs ys))" "Write (mapv + xs ys)"]
          ["(into [] (map (comp keyword :value :some-very-long-option-key) rows))" "Write (mapv ... rows)"]
          ["(into [] (filter odd? xs ys))" "Write (vec (filter odd? xs ys))"]
          ["(into [] (map inc #?(:clj xs)))" "Write (vec (map inc #?(:clj xs)))"]
          ["(into [] (map inc #_ys xs))" "Write (vec (map inc #_ys xs))"]
          ["(into [] (keys m))" "Write (vec (keys m))"]
          ["(into #{} (map inc xs))" "Write (set (map inc xs))"]]
         (mapv (juxt :form :hint) (:into-empty (parse ["(into [] (map inc xs))"
                                                       "(into [] (filter odd? xs))"
                                                       "(into [] (map + xs ys))"
                                                       "(into [] (map (comp keyword :value :some-very-long-option-key) rows))"
                                                       "(into [] (filter odd? xs ys))"
                                                       "(into [] (map inc #?(:clj xs)))"
                                                       "(into [] (map inc #_ys xs))"
                                                       "(into [] (keys m))"
                                                       "(into #{} (map inc xs))"]))))))

(deftest into-empty-vector-from-map-asks-for-vec-when-mapv-is-not-core
  (doseq [lines [["(let [mapv f] (into [] (map inc xs)))"]
                 ["(defn mapv [f xs] xs)" "(into [] (map inc xs))"]]]
    (is (= ["Write (vec (map inc xs))"]
           (->> lines parse :into-empty (mapv :hint)))
        (str/join " " lines))))

(deftest into-empty-finding-shortens-a-long-source-in-the-hint-only
  (is (= [["(into #{} (map (comp keyword :value) available-permission-options))" "Write (set ...)"]]
         (mapv (juxt :form :hint) (:into-empty (parse
                                                ["(into #{} (map (comp keyword :value) available-permission-options))"]))))))

(deftest into-that-is-no-pour-into-an-empty-literal-is-left-alone
  (is (empty? (into-empties ["(into [] (map inc) xs)"
                             "(into #{} (map :id) rows)"
                             "(into [1] (map inc xs))"
                             "(into #{:a} (keys m))"
                             "(into {} (map f xs))"
                             "(into () (map inc xs))"
                             "(into ^:m [] (map inc xs))"
                             "(into v (map inc xs))"
                             "(into [])"]))))

(deftest into-empty-with-comments-inside-is-flagged
  (is (= ["(into [;; nothing yet] (map inc xs))"
          "(into #{} (keys m))"]
         (into-empties ["(into [ ;; nothing yet\n] (map inc xs))"
                        "(into #{} #_old (keys m))"]))))

(deftest threaded-into-is-left-alone
  (is (empty? (into-empties ["(->> ys (into [] (map inc xs)))"
                             "(->> ys (into #{} (keys m)))"]))))

(deftest into-or-builder-that-is-not-core-is-left-alone
  (is (empty? (into-empties ["(lib/into #{} (keys m))"
                             "(let [set sorted-set] (into #{} (keys m)))"
                             "(let [vec f] (into [] (map inc xs)))"
                             "(let [map f] (into [] (map inc xs)))"
                             "(let [into f] (into #{} (keys m)))"])))
  (is (empty? (into-empties (assoc ns-info :shadowed-core #{"set"})
                            ["(into #{} (keys m))"]))
      "a set the ns form may take from elsewhere is no builder to ask for")
  (is (empty? (into-empties ["(defn vec [xs] xs)"
                             "(into [] (map inc xs))"])))
  (is (empty? (into-empties ["(defn map [f xs] xs)"
                             "(into [] (map inc xs))"]))
      "a map the namespace defines may return an array")
  (is (empty? (into-empties ["(defmacro into [& xs] xs)"
                             "(into #{} (keys m))"]))))

(deftest unevaluated-into-is-left-alone
  (is (empty? (into-empties ["'(into #{} (keys m))"
                             "(comment (into #{} (keys m)))"
                             "#_(into #{} (keys m))"]))))

(defn- plus-minus-ones
  ([lines] (plus-minus-ones ns-info lines))
  ([file-ns-info lines]
   (mapv :form (:plus-minus-one (parse idioms/group file-ns-info lines)))))

(deftest plus-or-minus-trailing-one-is-flagged
  (is (= ["(+ page 1)"
          "(- (count items) 1)"
          "#(+ % 1)"
          "(cljs.core/+ n 1)"
          "(- ^long n 1)"]
         (plus-minus-ones ["(+ page 1)"
                           "(- (count items) 1)"
                           "#(+ % 1)"
                           "(cljs.core/+ n 1)"
                           "(- ^long n 1)"]))))

(deftest plus-minus-one-finding-names-the-step-and-where-it-is
  (let [[finding] (:plus-minus-one (parse ["(defn f [page]" "  (+ page 1))"]))]
    (is (= {:kw '+
            :type :plus-minus-one
            :form "(+ page 1)"
            :file "views.cljs"
            :row 2
            :col 3
            :test "f"
            :hint "Write (inc page)"}
           finding))))

(deftest plus-minus-one-hint-asks-for-a-call-in-a-clojure-fn-literal
  (is (= ["Write #(inc %)" "Write #(dec %1)"]
         (mapv :hint (:plus-minus-one (parse idioms/group ns-info "core.clj" ["#(+ % 1)" "#(- %1 1)"]))))
      "unchecked math wraps (+ % 1) and (inc %) alike, where inc as a value checks")
  (is (= ["Write #(inc %)"]
         (mapv :hint (:plus-minus-one (parse idioms/group ns-info "core.cljc" ["#(+ % 1)"]))))))

(deftest plus-minus-one-hint-asks-for-the-bare-function-in-a-fn-literal
  (is (= [['+ "#(+ % 1)" "Write inc"]
          ['- "#(- %1 1)" "Write dec"]
          ['+ "#(+ (:n %) 1)" "Write #(inc (:n %))"]
          ['- "#(- (count (filter :selected? (:permission-options %))) 1)" "Write #(dec ...)"]]
         (mapv (juxt :kw :form :hint) (:plus-minus-one
                                       (parse ["#(+ % 1)" "#(- %1 1)" "#(+ (:n %) 1)"
                                               "#(- (count (filter :selected? (:permission-options %))) 1)"]))))))

(deftest plus-minus-one-finding-shortens-a-long-operand-in-the-hint-only
  (is (= [["(- (count (filter :selected? available-permission-options)) 1)" "Write (dec ...)"]]
         (mapv (juxt :form :hint) (:plus-minus-one (parse
                                                    ["(- (count (filter :selected? available-permission-options)) 1)"]))))))

(deftest plus-or-minus-what-is-no-trailing-one-is-left-alone
  (is (empty? (plus-minus-ones ["(+ 1 page)"
                                "(- 1 n)"
                                "(+ x 1.0)"
                                "(+ x 1N)"
                                "(+ x 1M)"
                                "(+ x 2)"
                                "(+ x +1)"
                                "(+ x y 1)"
                                "(+ x 1 1)"
                                "(+ 30 1)"
                                "(- 0.5 1)"
                                "(+ x)"
                                "(+ x one)"
                                "(* x 1)"
                                "(+ x #?(:cljs 1))"]))))

(deftest plus-minus-one-with-comments-inside-is-flagged
  (is (= ["(+ n 1)"
          "(- n 1)"]
         (plus-minus-ones ["(+ n ;; next\n 1)"
                           "(- n #_2 1)"]))))

(deftest plus-minus-one-of-a-reader-conditional-is-left-alone
  (is (empty? (plus-minus-ones ["(+ #?(:clj n) 1)"
                                "(+ #?@(:clj [a b]) 1)"]))))

(deftest threaded-plus-minus-one-is-left-alone
  (is (empty? (plus-minus-ones ["(-> n (+ m 1))"
                                "(->> n (- m 1))"
                                "(cond-> n flag (+ m 1))"
                                "(-> n (inc) #?(:cljs (+ m 1)))"
                                "(-> m (->> (+ n 1)))"
                                "(some-> n (+ m 1))"
                                "(some->> n (+ m 1))"
                                "(doto n (+ m 1))"
                                "(cond->> n flag (- m 1))"
                                "#(-> % (+ off 1))"
                                "#(->> % (- total 1))"
                                "#(cond-> % x (+ y 1))"
                                "#(doto % (- y 1))"
                                "#(some-> % (+ y 1))"])))
  (is (= ["(+ v 1)" "(+ n 1)"]
         (plus-minus-ones ["(as-> n v (+ v 1))"
                           "(as-> (+ n 1) v (str v))"]))
      "an as-> step writes its operand out, and its value binds nothing"))

(deftest plus-minus-one-or-step-that-is-not-core-is-left-alone
  (is (empty? (plus-minus-ones ["(lib/+ n 1)"
                                "(let [inc f] (+ n 1))"
                                "(let [dec f] (- n 1))"
                                "(let [+ f] (+ n 1))"
                                "(fn [- n] (- n 1))"
                                "(letfn [(step [inc x] (+ x 1))] (step f 1))"
                                "(letfn [(step ([x] x) ([inc x] (+ x 1)))] (step f 1))"
                                "(this-as inc (+ x 1))"
                                "(try (f) (catch :default inc (+ x 1)))"
                                "(are [inc x] (= 2 (+ x 1)) f 1)"
                                "(-> x (as-> inc (+ y 1)))"])))
  (is (empty? (plus-minus-ones (assoc ns-info :shadowed-core #{"inc"})
                               ["(+ n 1)"]))
      "an inc the ns form may take from elsewhere is no step to ask for")
  (is (empty? (plus-minus-ones ["(defn dec [n] n)"
                                "(- n 1)"])))
  (is (empty? (plus-minus-ones ["(defmacro + [& xs] xs)"
                                "(+ n 1)"]))))

(deftest unevaluated-plus-minus-one-is-left-alone
  (is (empty? (plus-minus-ones ["'(+ n 1)"
                                "(comment (+ n 1))"
                                "#_(+ n 1)"
                                "(case x (+ n 1) :a :b)"
                                "(. o (- n 1))"]))))

(defn- negated-equalities
  ([lines] (negated-equalities ns-info lines))
  ([file-ns-info lines]
   (mapv :form (:negated-equality (parse idioms/group file-ns-info lines)))))

(deftest not-of-an-equality-is-flagged
  (is (= ["(not (= before after))"
          "(not (= a b c))"
          "#(not (= % :done))"
          "(cljs.core/not (clojure.core/= a b))"
          "(not (= a #?(:clj b :cljs c)))"
          "(not (= ;; why a b))"]
         (negated-equalities ["(not (= before after))"
                              "(not (= a b c))"
                              "#(not (= % :done))"
                              "(cljs.core/not (clojure.core/= a b))"
                              "(not (= a #?(:clj b :cljs c)))"
                              "(not #_old (= ;; why\n a b))"]))))

(deftest negated-equality-finding-names-not-equal-and-where-it-is
  (let [[finding] (:negated-equality (parse ["(defn f [a b]" "  (not (= a b)))"]))]
    (is (= {:kw 'not
            :type :negated-equality
            :form "(not (= a b))"
            :file "views.cljs"
            :row 2
            :col 3
            :test "f"
            :hint "Write (not= a b)"}
           finding))))

(deftest negated-equality-hint-keeps-a-fn-literal-and-shortens-a-long-argument
  (is (= ["Write #(not= % :done)"
          "Write (not= ... :done)"]
         (mapv :hint (:negated-equality (parse ["#(not (= % :done))"
                                                "(not (= (get-in response [:body :results :status]) :done))"]))))))

(deftest negated-equality-tested-by-if-or-when-is-not-negated-test
  (let [result (parse ["(if (not (= a b)) :x :y)"
                       "(when (not (clojure.core/= a b)) :x)"])]
    (is (= ["(not (= a b))" "(not (clojure.core/= a b))"]
           (mapv :form (:negated-equality result))))
    (is (empty? (:negated-test result))))
  (is (= ["(when (not (:= m)) :x)"]
         (negated-tests ["(when (not (:= m)) :x)"]))
      "a keyword named = is no equality"))

(deftest not-of-what-is-no-equality-is-left-alone
  (is (empty? (negated-equalities ["(not (== a b))"
                                   "(not (not= a b))"
                                   "(not (= a))"
                                   "(not (=))"
                                   "(not (= a b) c)"
                                   "(not ^:m (= a b))"
                                   "(not #?(:clj (= a b) :cljs (= a c)))"
                                   "(not eq)"
                                   "(not)"
                                   "(not [= a b])"]))))

(deftest threaded-negated-equality-is-left-alone
  (is (empty? (negated-equalities ["(-> ok? (not (= a b)))"
                                   "(->> ok? (not (= a b)))"
                                   "#(-> % (not (= a b)))"]))))

(deftest negated-equality-that-is-not-core-is-left-alone
  (is (empty? (negated-equalities ["(lib/not (= a b))"
                                   "(not (lib/= a b))"
                                   "(let [= f] (not (= a b)))"
                                   "(let [not f] (not (= a b)))"
                                   "(let [not= f] (not (= a b)))"])))
  (is (empty? (negated-equalities (assoc ns-info :shadowed-core #{"not="})
                                  ["(not (= a b))"]))
      "a not= the ns form may take from elsewhere is no fix to ask for")
  (is (empty? (negated-equalities ["(defn not= [a b] a)"
                                   "(not (= a b))"])))
  (is (empty? (negated-equalities ["(defn = [a b] a)"
                                   "(not (= a b))"])))
  (is (empty? (negated-equalities ["(defmacro not [x] x)"
                                   "(not (= a b))"]))))

(deftest unevaluated-negated-equality-is-left-alone
  (is (empty? (negated-equalities ["'(not (= a b))"
                                   "(comment (not (= a b)))"
                                   "#_(not (= a b))"
                                   "(case x (not (= a b)) :a :b)"]))))

(deftest call-inside-a-case-constant-is-left-alone
  (let [result (parse ["(case x [(not (= a b))] 1 2)"
                       "(case x ((not (= a b)) foo) 1 2)"
                       "(case x [(if (not (pos? a)) 1 2)] 1 2)"
                       "(case x [(+ n 1)] 1 2)"
                       "(case x [(into [] (map inc xs))] 1 2)"
                       "(case x [(cond a 1 :else nil)] 1 2)"])]
    (is (every? empty? (vals (dissoc result :nested-call-chain))))))

(deftest call-in-a-case-result-is-flagged
  (is (= ["(not (= a b))" "(not (= c d))"]
         (negated-equalities ["(case x :k (not (= a b)) (not (= c d)))"]))))

(deftest negated-test-reports-a-not-of-an-equality-negated-equality-cannot
  (is (= ["(if (not (lib/= a b)) 1 2)"
          "(when (not (= a)) 1)"
          "(when (not (= a b)) 1)"
          "(when (not (= a b)) 1)"]
         (negated-tests ["(if (not (lib/= a b)) 1 2)"
                         "(when (not (= a)) 1)"
                         "(fn [= a b] (when (not (= a b)) 1))"
                         "(fn [not= a b] (when (not (= a b)) 1))"])))
  (is (= ["(if (not (= a b)) 1 2)"]
         (negated-tests (assoc ns-info :shadowed-core #{"not="})
                        ["(if (not (= a b)) 1 2)"]))
      "a not= the ns form may take from elsewhere leaves the fold to negated-test")
  (is (= ["(if (not (= a b)) 1 2)"]
         (negated-tests ["(defn not= [a b] a)"
                         "(if (not (= a b)) 1 2)"]))
      "a not= the namespace defines leaves the fold to negated-test"))

(defn- true-clauses
  ([lines] (true-clauses ns-info lines))
  ([file-ns-info lines]
   (mapv :form (:unconditional-cond-threading (parse idioms/group file-ns-info lines)))))

(deftest conditional-thread-with-true-clause-is-flagged
  (is (= ["(cond-> db true (assoc :loading? true) ...2 more...)"
          "(cond->> xs true (map inc) ...1 more...)"
          "(cond-> db ...1 before... true (update :counter inc))"
          "(cond-> db true (assoc :a 1))"
          "#(cond-> % true inc)"
          "(clojure.core/cond-> db true (assoc :a 1))"
          "(cljs.core/cond->> xs true (map inc))"
          "(cond-> db true (assoc :a 1))"]
         (true-clauses ["(cond-> db\n  true (assoc :loading? true)\n  reset? (dissoc :cache)\n  true (update :counter inc))"
                        "(cond->> xs\n  true (map inc)\n  needs-filter? (filter pos?))"
                        "(cond-> db reset? (dissoc :cache) true (update :counter inc))"
                        "(cond-> db true (assoc :a 1))"
                        "#(cond-> % true inc)"
                        "(clojure.core/cond-> db true (assoc :a 1))"
                        "(cljs.core/cond->> xs true (map inc))"
                        "(cond-> db ;; always\n  #_flag true (assoc :a 1))"]))))

(deftest true-clause-finding-names-the-thread-and-where-it-is
  (let [[finding] (:unconditional-cond-threading (parse ["(defn load [db]" "  (cond->> db true (map inc)))"]))]
    (is (= {:kw 'cond->>
            :type :unconditional-cond-threading
            :form "(cond->> db true (map inc))"
            :file "views.cljs"
            :row 2
            :col 3
            :test "load"
            :hint "Thread (map inc) with ->>: its test is true, so it always runs"}
           finding))))

(deftest true-clause-hint-keeps-steps-in-order
  (is (= ["Thread the 2 steps tested true with ->: they always run"
          "Thread the step tested true with ->: its test is true, so it always runs"
          "Thread the cond-> into (assoc :cache {}) with ->: its test is true, so it always runs after the clauses above it"
          "Thread the cond->> into the 2 steps tested true with ->>, keeping their order: they always run"]
         (mapv :hint (:unconditional-cond-threading
                      (parse ["(cond-> db true (assoc :a 1) true (assoc :c 2) flag (dissoc :b))"
                              "(cond-> db true (assoc-in db [:some :very :long :path :here] {:value 1}))"
                              "(cond-> db reset? (dissoc :cache) true (assoc :cache {}))"
                              "(cond->> xs true (map inc) flag (filter pos?) true (take 2))"]))))
      "a step after a conditional one stays after it"))

(deftest true-clause-form-leaves-out-a-long-expression-or-step
  (is (= ["(cond-> ... true ...)"]
         (true-clauses [(str "(cond-> (get-in db [:search-panel :results :items])"
                             " true (assoc-in [:search-panel :loading?] true))")]))))

(deftest true-clause-form-survives-wrapping-expression-or-step
  (is (= ["(cond-> (get db :x) true (assoc :a 1))"
          "(cond-> (get db :x) true (assoc :a 1))"
          "(cond-> db true (assoc :a 1))"]
         (true-clauses ["(cond-> (get db :x) true (assoc :a 1))"
                        "(cond-> (get db\n             :x)\n  true (assoc\n         :a 1))"
                        (str "(cond-> db\n  true (assoc"
                             "\n                                            :a 1))")]))
      "the length is measured on one line, however deep the indent")
  (is (= ["(cond-> ... true ...)"
          "(cond-> db true ...)"]
         (true-clauses ["(cond-> (get db ; why\n :x) true (str \"a\nb\"))"
                        "(cond-> db true (assoc :a ; why\n 1))"]))
      "a comment or a string spanning lines, in the expression or the step"))

(deftest test-that-is-no-literal-true-is-left-alone
  (is (empty? (true-clauses ["(cond-> db (always-true? ctx) (assoc :a 1) reset? (dissoc :cache))"
                             "(cond-> db false (assoc :a 1))"
                             "(cond-> db nil (assoc :a 1))"
                             "(cond-> db :always (assoc :a 1))"
                             "(cond-> db 'true (assoc :a 1))"
                             "(cond-> db ^:x true (assoc :a 1))"
                             "(cond-> db truthy (assoc :a 1))"
                             "(cond-> true flag not)"
                             "(cond-> db flag true)"]))))

(deftest plain-thread-is-left-alone
  (is (empty? (true-clauses ["(-> db (assoc :a 1) (update :counter inc))"
                             "(->> xs (map inc) (filter true?))"
                             "(some-> db true (assoc :a 1))"
                             "(cond db true (assoc :a 1))"]))))

(deftest conditional-thread-of-odd-shape-is-left-alone
  (is (empty? (true-clauses ["(cond-> db true)"
                             "(cond-> db true (assoc :a 1) flag)"
                             "(cond->)"]))
      "a clause without its step does not compile, so it is no thread to read"))

(deftest conditional-thread-holding-other-reader-macro-is-flagged
  (is (= ["(cond-> #js {} true (doto (aset \"a\" 1)))"
          "(cond-> #inst \"2020\" true str)"]
         (true-clauses ["(cond-> #js {} true (doto (aset \"a\" 1)))"
                        "(cond-> #inst \"2020\" true str)"]))))

(deftest conditional-thread-holding-reader-conditional-is-left-alone
  (is (empty? (true-clauses ["(cond-> db #?@(:cljs [flag (assoc :a 1)]) true (assoc :b 2))"
                             "(cond-> db #?(:cljs true :clj false) (assoc :a 1))"
                             "(cond-> #?(:cljs db :clj m) true (assoc :a 1))"]))))

(deftest threaded-conditional-thread-is-left-alone
  (is (empty? (true-clauses ["(-> db (cond-> true (assoc :a 1)))"
                             "(->> xs (cond->> true (map inc)))"
                             "(-> db (cond-> flag true))"
                             "(-> db (cond-> true (assoc :a 1) flag (dissoc :b)))"]))
      "a step takes its expression from the thread, so it writes whole pairs"))

(deftest conditional-thread-that-is-not-core-is-left-alone
  (is (empty? (true-clauses ["(lib/cond-> db true (assoc :a 1))"
                             "(fn [cond->] (cond-> db true (assoc :a 1)))"
                             "(let [-> identity] (cond-> db true (assoc :a 1)))"
                             "(defn cond->> [x] x)"
                             "(cond->> xs true (map inc))"])))
  (is (empty? (true-clauses (assoc ns-info :shadowed-core #{"cond->"})
                            ["(cond-> db true (assoc :a 1))"]))
      "a cond-> the ns form may take from elsewhere")
  (is (empty? (true-clauses (assoc ns-info :shadowed-core #{"->>"})
                            ["(cond->> xs true (map inc))"]))
      "a ->> the fix would ask for that may not be core's"))

(deftest unevaluated-conditional-thread-is-left-alone
  (is (empty? (true-clauses ["'(cond-> db true (assoc :a 1))"
                             "(comment (cond-> db true (assoc :a 1)))"
                             "#_(cond-> db true (assoc :a 1))"
                             "(case x (cond-> db true (assoc :a 1)) :a :b)"
                             "(. o (cond-> db true (assoc :a 1)))"]))))

(defn- vecs-of-map-filter
  ([lines] (vecs-of-map-filter ns-info lines))
  ([file-ns-info lines]
   (mapv :form (:vec-of-map-filter (parse idioms/group file-ns-info lines)))))

(deftest vec-of-map-or-filter-is-flagged
  (is (= ["(vec (map :id rows))"
          "(vec (map + xs ys zs))"
          "(vec (filter odd? xs))"
          "#(vec (map inc %))"
          "(clojure.core/vec (cljs.core/filter odd? xs))"
          "(vec (map inc (concat a #_b c)))"]
         (vecs-of-map-filter ["(vec (map :id rows))"
                              "(vec (map + xs ys zs))"
                              "(vec (filter odd? xs))"
                              "#(vec (map inc %))"
                              "(clojure.core/vec (cljs.core/filter odd? xs))"
                              "(vec (map inc (concat a #_b c)))"]))))

(deftest vec-of-map-or-filter-finding-names-the-fused-call-and-where-it-is
  (let [[finding] (:vec-of-map-filter (parse ["(defn f [rows]" "  (vec (filter :active? rows)))"]))]
    (is (= {:kw 'vec
            :type :vec-of-map-filter
            :form "(vec (filter :active? rows))"
            :file "views.cljs"
            :row 2
            :col 3
            :test "f"
            :hint "Write (filterv :active? rows)"}
           finding)))
  (is (not (contains? (first (:vec-of-map-filter (parse ["(vec (map f xs))"]))) :test))
      "top-level form names no definition"))

(deftest vec-of-map-or-filter-hint-keeps-a-fn-literal-and-shortens-a-long-argument
  (is (= ["Write #(mapv inc %)"
          "Write (mapv ... rows)"]
         (mapv :hint (:vec-of-map-filter (parse ["#(vec (map inc %))"
                                                 "(vec (map (comp keyword :value :some-very-long-option-key) rows))"]))))))

(deftest vec-of-what-is-no-collection-call-of-map-or-filter-is-left-alone
  (is (empty? (vecs-of-map-filter ["(vec (map inc))"
                                   "(vec (filter odd?))"
                                   "(vec (map))"
                                   "(vec (filter odd? xs ys))"
                                   "(vec (remove odd? xs))"
                                   "(vec (keep f xs))"
                                   "(vec xs)"
                                   "(vec)"
                                   "(vec (map f xs) ys)"
                                   "(vec [map f xs])"
                                   "(vec #{filter odd? xs})"
                                   "(vec #(map f %))"
                                   "(vec ^:m (map f xs))"
                                   "(set (map f xs))"]))))

(deftest vec-of-map-or-filter-with-comment-or-discard-between-calls-is-left-alone
  (is (empty? (vecs-of-map-filter ["(vec ;; why\n (map f xs))"
                                   "(vec #_old (map f xs))"
                                   "(vec (map ;; why\n f xs))"
                                   "(vec (map f #_ys xs))"]))))

(deftest vec-of-map-or-filter-holding-reader-conditional-is-left-alone
  (is (empty? (vecs-of-map-filter ["(vec (map f #?(:clj xs)))"
                                   "(vec (map f a #?@(:clj [b c])))"
                                   "(vec #?(:clj (map f xs)))"]))))

(deftest threaded-vec-of-map-or-filter-is-left-alone
  (is (empty? (vecs-of-map-filter ["(-> x (vec (map f xs)))"
                                   "(->> ys (vec (filter p xs)))"]))))

(deftest vec-map-or-filter-that-is-not-core-is-left-alone
  (is (empty? (vecs-of-map-filter ["(lib/vec (map f xs))"
                                   "(vec (lib/map f xs))"
                                   "(let [vec f] (vec (map g xs)))"
                                   "(let [map f] (vec (map g xs)))"
                                   "(let [filter f] (vec (filter g xs)))"
                                   "(let [mapv f] (vec (map g xs)))"
                                   "(let [filterv f] (vec (filter g xs)))"])))
  (is (empty? (vecs-of-map-filter (assoc ns-info :shadowed-core #{"filterv"})
                                  ["(vec (filter p xs))"]))
      "filterv the ns form may take from elsewhere is no call to ask for")
  (doseq [[definition line] [["(defn vec [xs] xs)" "(vec (map f xs))"]
                             ["(defn map [f xs] xs)" "(vec (map f xs))"]
                             ["(defmacro filter [p xs] xs)" "(vec (filter p xs))"]
                             ["(defn mapv [f xs] xs)" "(vec (map f xs))"]
                             ["(defn filterv [p xs] xs)" "(vec (filter p xs))"]]]
    (is (empty? (vecs-of-map-filter [definition line]))
        (str "namespace defines what fix relies on: " definition))))

(deftest unevaluated-vec-of-map-or-filter-is-left-alone
  (is (empty? (vecs-of-map-filter ["'(vec (map f xs))"
                                   "`(vec (map f xs))"
                                   "(comment (vec (map f xs)))"
                                   "#_(vec (map f xs))"
                                   "(case x (vec (map f xs)) :a :b)"]))))

(deftest thread-ending-in-map-or-filter-and-vec-is-flagged
  (is (= [["(->> rows (map :id) vec)" "Write (mapv :id) in place of (map :id) vec"]
          ["(->> xs (filter odd?) vec)" "Write (filterv odd?) in place of (filter odd?) vec"]
          ["(->> xs (map + ys) vec)" "Write (mapv + ys) in place of (map + ys) vec"]
          ["(->> xs (remove nil?) (map inc) clojure.core/vec)" "Write (mapv inc) in place of (map inc) vec"]
          ["#(->> % (map inc) vec)" "Write (mapv inc) in place of (map inc) vec"]
          ["(cljs.core/->> xs (map inc) vec)" "Write (mapv inc) in place of (map inc) vec"]
          ["(->> xs (map inc) vec)" "Write (mapv inc) in place of (map inc) vec"]
          ["(->> xs (map (comp keyword :value :some-very-long-option-key)) vec)" "Write (mapv ...) in place of ... vec"]]
         (mapv (juxt :form :hint) (:vec-of-map-filter
                                   (parse ["(->> rows (map :id) vec)"
                                           "(->> xs (filter odd?) vec)"
                                           "(->> xs (map + ys) vec)"
                                           "(->> xs (remove nil?) (map inc) clojure.core/vec)"
                                           "#(->> % (map inc) vec)"
                                           "(cljs.core/->> xs (map inc) vec)"
                                           "(-> (->> xs (map inc) vec) count)"
                                           "(->> xs (map (comp keyword :value :some-very-long-option-key)) vec)"]))))))

(deftest thread-not-ending-in-map-or-filter-and-vec-is-left-alone
  (is (empty? (vecs-of-map-filter ["(->> (map f xs) vec)"
                                   "(->> (filter p) vec)"
                                   "(->> xs (map f) vec count)"
                                   "(->> xs (map f) (vec))"
                                   "(->> xs (map f) set)"
                                   "(->> xs (map f) :vec)"
                                   "(->> xs (map) vec)"
                                   "(->> xs (filter p ys) vec)"
                                   "(->> xs (remove p) vec)"
                                   "(->> xs [map f] vec)"
                                   "(->> xs #?(:cljs (map f)) vec)"
                                   "(->> xs (map f #?(:clj g)) vec)"
                                   "(-> xs (map f) vec)"
                                   "(some->> xs (map f) vec)"]))))

(deftest thread-with-comment-or-discard-is-left-alone
  (is (empty? (vecs-of-map-filter ["(->> xs (map f) ;; why\n vec)"
                                   "(->> xs (map f) #_(filter p) vec)"
                                   "(->> xs (map ;; why\n f) vec)"]))))

(deftest thread-that-is-a-step-is-left-alone
  (is (empty? (vecs-of-map-filter ["(-> m (->> (map f) vec))"
                                   "(->> ys (->> xs (map f) vec))"
                                   "(cond->> ys flag (->> xs (map f) vec))"]))
      "thread above passes an argument that may land after vec"))

(deftest thread-whose-heads-are-not-core-is-left-alone
  (is (empty? (vecs-of-map-filter ["(lib/->> xs (map f) vec)"
                                   "(->> xs (lib/map f) vec)"
                                   "(->> xs (map f) lib/vec)"
                                   "(->> xs (map f) helper)"
                                   "(let [vec f] (->> xs (map g) vec))"
                                   "(let [->> f] (->> xs (map g) vec))"
                                   "(let [filterv f] (->> xs (filter g) vec))"])))
  (is (empty? (vecs-of-map-filter (assoc ns-info :shadowed-core #{"vec"})
                                  ["(->> xs (map f) vec)"]))
      "vec the ns form may take from elsewhere")
  (doseq [definition ["(defn vec [xs] xs)"
                      "(defmacro ->> [& xs] xs)"]]
    (is (empty? (vecs-of-map-filter [definition "(->> xs (map f) vec)"]))
        (str "namespace defines what thread relies on: " definition))))

(deftest vec-of-thread-ending-in-map-or-filter-is-flagged
  (is (= [["(vec (->> xs distinct (map g) (filter p)))" "Write (->> ... (filterv p))"]
          ["(vec (->> rows (map :id)))" "Write (->> ... (mapv :id))"]
          ["(vec (->> xs (map + ys zs)))" "Write (->> ... (mapv + ys zs))"]
          ["#(vec (->> % (map inc)))" "Write #(->> ... (mapv inc))"]
          ["(clojure.core/vec (cljs.core/->> xs (cljs.core/filter odd?)))" "Write (->> ... (filterv odd?))"]
          ["(vec (->> xs (map (comp keyword :value :some-very-long-option-key))))" "Write (->> ... (mapv ...))"]]
         (mapv (juxt :form :hint) (:vec-of-map-filter
                                   (parse ["(vec (->> xs distinct (map g) (filter p)))"
                                           "(vec (->> rows (map :id)))"
                                           "(vec (->> xs (map + ys zs)))"
                                           "#(vec (->> % (map inc)))"
                                           "(clojure.core/vec (cljs.core/->> xs (cljs.core/filter odd?)))"
                                           "(vec (->> xs (map (comp keyword :value :some-very-long-option-key))))"]))))))

(deftest vec-of-thread-not-ending-in-map-or-filter-is-left-alone
  (is (empty? (vecs-of-map-filter ["(vec (->> (map f xs)))"
                                   "(vec (->> xs))"
                                   "(vec (->>))"
                                   "(vec (->> xs (map f) count))"
                                   "(vec (->> xs (map)))"
                                   "(vec (->> xs (filter p ys)))"
                                   "(vec (->> xs (remove p)))"
                                   "(vec (->> xs [map f]))"
                                   "(vec (->> xs (map f)) ys)"
                                   "(vec (-> xs (map f)))"
                                   "(vec (some->> xs (map f)))"]))))

(deftest vec-of-thread-with-comment-discard-or-reader-conditional-is-left-alone
  (is (empty? (vecs-of-map-filter ["(vec ;; why\n (->> xs (map f)))"
                                   "(vec (->> xs ;; why\n (map f)))"
                                   "(vec (->> xs #_(remove p) (map f)))"
                                   "(vec (->> xs (map ;; why\n f)))"
                                   "(vec (->> xs (map f #?(:clj ys))))"
                                   "(vec (->> xs (map f) #?(:clj (filter p))))"]))
      "rewrite would lose comment or discard, or misread reader conditional")
  (is (empty? (vecs-of-map-filter ["(vec (->> #?(:clj xs) (map f)))"]))
      "on cljs map would be starting value"))

(deftest vec-of-thread-whose-heads-are-not-core-is-left-alone
  (is (empty? (vecs-of-map-filter ["(lib/vec (->> xs (map f)))"
                                   "(vec (lib/->> xs (map f)))"
                                   "(vec (->> xs (lib/map f)))"
                                   "(let [->> f] (vec (->> xs (map g))))"
                                   "(let [mapv f] (vec (->> xs (map g))))"])))
  (is (empty? (vecs-of-map-filter (assoc ns-info :shadowed-core #{"->>"})
                                  ["(vec (->> xs (map f)))"]))
      "->> the ns form may take from elsewhere")
  (doseq [definition ["(defmacro ->> [& xs] xs)"
                      "(defn filterv [p xs] xs)"]]
    (is (empty? (vecs-of-map-filter [definition "(vec (->> xs (filter p)))"]))
        (str "namespace defines what fix relies on: " definition))))

(deftest unevaluated-or-threaded-vec-of-thread-is-left-alone
  (is (empty? (vecs-of-map-filter ["'(vec (->> xs (map f)))"
                                   "(comment (vec (->> xs (map f))))"
                                   "#_(vec (->> xs (map f)))"
                                   "(case x (vec (->> xs (map f))) :a :b)"
                                   "(->> ys (vec (->> xs (map f))))"
                                   "(-> y (vec (->> xs (map f))))"]))))

(deftest nested-call-chain-hint-on-vec-of-map-or-filter-leads-to-flagged-form
  (let [[chain] (:nested-call-chain (parse ["(vec (filter f (map g (distinct xs))))"]))
        followed (parse [(str "(vec " (:rewrite chain) ")")])]
    (is (= "(->> xs distinct (map g) (filter f))" (:rewrite chain))
        "chain is threaded below vec")
    (is (= ["Write (->> ... (filterv f))"] (mapv :hint (:vec-of-map-filter followed)))
        "vec around thread asks for filterv as its last step")
    (is (empty? (:nested-call-chain followed))
        "thread under vec is no chain")
    (is (every? empty? (vals (parse ["(->> xs distinct (map g) (filterv f))"])))
        "thread ending in filterv leaves nothing to flag")))

(deftest vec-of-thread-is-no-chain-step
  (let [found (parse ["(count (vec (->> xs distinct sort (map f))))"
                      "(first (sort (vec (->> xs (map f)))))"])]
    (is (= ["(vec (->> xs distinct sort (map f)))" "(vec (->> xs (map f)))"]
           (mapv :form (:vec-of-map-filter found)))
        "vec of thread ending in map is flagged inside a call")
    (is (empty? (:nested-call-chain found))
        "vec that rule flags ends chain")))

(deftest nested-call-chain-leaves-vec-of-map-or-filter-to-its-rule
  (let [found (parse ["(vec (filter f (map g xs)))"
                      "(vec (filter f (map g (distinct xs))))"])]
    (is (= ["(->> xs distinct (map g) (filter f))"] (mapv :rewrite (:nested-call-chain found)))
        "chain is threaded without vec, so two calls below it are no chain")
    (is (= ["Write (filterv f (map g xs))" "Write (filterv f (map g (distinct xs)))"]
           (mapv :hint (:vec-of-map-filter found)))
        "vec is this rule's alone"))
  (let [found (parse ["(filterv f (map g (distinct xs)))"])]
    (is (= ["(->> xs distinct (map g) (filterv f))"] (mapv :rewrite (:nested-call-chain found)))
        "chain is threaded once filterv is written")
    (is (empty? (:vec-of-map-filter found))
        "thread of filterv leaves nothing to flag")))

(defn- bang-bindings [code]
  (:bang-prefixed-binding (parse [code])))

(defn- bang-identities [code]
  (baseline/result->identities {:bang-prefixed-binding (bang-bindings code)}))

(deftest bang-binding-migration-preserves-review-cardinalities
  (doseq [[source old-count current-count]
          [["(defn panel [] (let [!x 1 !x 2] !x))" 1 2]
           ["(defn panel [] [(let [!x 1] !x) (let [!x 1] (+ !x 1))])" 2 1]
           ["(defn panel [] (let [!x #?(:clj 1 :cljs 2)] !x))" 1 1]
           ["(defn panel [] (let [!x #?(:clj 1 :cljs 2) !x 2] !x))" 1 2]
           ["(defn panel [] (let [[!x !x] [1 2]] !x))" 1 1]
           ["(defn panel [m] (let [{:keys [a/!x b/!x]} m] !x))" 1 2]
           ["(defn panel [] (letfn [(!x [] 1) (!x [] 2)] (!x)))" 1 2]]]
    (let [findings (bang-bindings source)
          old (into #{} (map #(assoc (baseline/issue->identity :bang-prefixed-binding %) :form (:form %))) findings)
          current (bang-identities source)]
      (is (= [old-count current-count] [(count old) (count current)])
          "written forms exercise different legacy and current identity counts")
      (is (= {:new #{}
              :present current
              :fixed #{}}
             (baseline/diff-baseline old current))
          "unchanged source migrates without new or fixed findings"))))

(deftest bang-binding-letfn-definitions-stay-distinct
  (let [before (bang-identities "(defn panel [] [(letfn [(!step [] 1)] (!step))])")
        after (bang-identities "(defn panel [] [(letfn [(!step [] 1)] (!step)) (letfn [(!step [] 2)] (!step))])")
        added (assoc (first before) :form "!step [] 2")]
    (is (= #{"!step [] 1" "!step [] 2"} (set (map :form after)))
        "letfn identity retains definition head parameters and distinguishing body")
    (is (= {:new #{added}
            :present before
            :fixed #{}}
           (baseline/diff-baseline before after))
        "adding same name and parameters with another body reports new binding"))
  (is (= #{"!step [x] x" "!step [x y] y" "!step ([x] x) ([x y] y)"}
         (set (map :binding-form
                   (bang-bindings "(letfn [(!step [x] x) (!step [x y] y) (!step ([x] x) ([x y] y))] nil)"))))
      "single and multiple arities retain their parameter vectors"))

(deftest bang-binding-baseline-survives-body-edit
  (let [before (bang-identities "(defn panel [] (let [!open (atom false)] [:div {:open? @!open}]))")
        after (bang-identities "(defn panel [] (let [!open (atom false)] [:div {:open? @!open :title \"Settings\"}]))")]
    (is (= {:new #{}
            :present after
            :fixed #{}}
           (baseline/diff-baseline before after))
        "body edit preserves binding identity")))

(deftest bang-binding-baseline-survives-other-local-rename
  (let [before (bang-identities "(defn panel [] (let [title \"Settings\" !open (atom false)] [title @!open]))")
        after (bang-identities "(defn panel [] (let [label \"Settings\" !open (atom false)] [label @!open]))")]
    (is (= before after)
        "rename of another binding and its uses preserves identity")))

(deftest bang-binding-baseline-separates-initializers
  (let [identities (bang-identities "(defn panel [] [(let [!open (atom false)] @!open) (let [!open (atom true)] @!open)])")]
    (is (= #{{:rule :bang-prefixed-binding
              :file "views.cljs"
              :test "panel"
              :kind '!open
              :form "!open (atom false)"}
             {:rule :bang-prefixed-binding
              :file "views.cljs"
              :test "panel"
              :kind '!open
              :form "!open (atom true)"}}
           identities)
        "same name in one definition keeps distinct initializers")
    (is (= 1 (count (:fixed (baseline/diff-baseline
                             identities
                             (bang-identities "(defn panel [] (let [!open (atom true)] @!open))")))))
        "fixing one binding leaves the other present")))

(deftest bang-binding-baseline-normalizes-pair
  (is (= (bang-identities "(let [!open (atom false)] @!open)")
         (bang-identities "(let [!open\n (atom\n false\n )] @!open)"))
      "binding pair normalizes whitespace like other forms"))

(deftest bang-binding-baseline-stores-parameter-entry
  (is (= #{{:rule :bang-prefixed-binding
            :file "views.cljs"
            :test "panel"
            :kind '!source
            :form "!source"}}
         (bang-identities "(defn panel [!source] [:div !source])"))
      "parameter identity holds only its entry"))

(deftest bang-binding-baseline-stores-destructuring-entry
  (is (= #{{:rule :bang-prefixed-binding
            :file "views.cljs"
            :test "panel"
            :kind '!source
            :form "!source"}}
         (bang-identities "(defn panel [data] (let [{:keys [!source]} data] [:div !source]))"))
      "destructuring identity leaves out container and initializer"))

(deftest bang-binding-baseline-stores-def-pair
  (is (= #{"!ready (atom false)"}
         (set (map :form (bang-identities "(def !ready (atom false))"))))
      "def identity includes its initializer"))

(deftest bang-binding-baseline-stores-defonce-pair
  (is (= #{"!ready (atom false)"}
         (set (map :form (bang-identities "(defonce !ready (atom false))"))))
      "defonce identity includes its initializer"))

(deftest bang-binding-baseline-survives-platform-hint-change
  (let [before (str "(let [!node #?(:clj (atom nil) :cljs (atom false))] "
                    "#?(:clj @!node :cljs [:div {:ref !node}]))")
        after (str "(let [!node #?(:clj (atom nil) :cljs (atom false))] "
                   "#?(:clj [:div {:ref !node}] :cljs @!node))")]
    (is (= (bang-identities before) (bang-identities after))
        "body hint priority cannot choose a different platform initializer")
    (is (= #{"!node (atom nil)"} (->> before bang-identities (map :form) set))
        "merged binding identity uses first platform view consistently")))

(deftest bang-binding-baseline-stores-metadata-binding-pair
  (is (= #{"!source (atom nil)"}
         (set (map :form (bang-identities "(let [^js !source (atom nil)] @!source)"))))
      "metadata binding keeps its initializer"))

(deftest bang-prefixed-let-binding
  (is (= 1 (count (bang-bindings "(let [!open (atom false)] @!open)")))
      "let binding reports only binding sites"))

(deftest bang-prefixed-letfn-name
  (is (= 1 (count (bang-bindings "(letfn [(!open [] true)] (!open))")))
      "letfn name reports only binding sites"))

(deftest bang-prefixed-letfn-parameter
  (is (= 1 (count (bang-bindings "(letfn [(open [!value] !value)] (open true))")))
      "letfn parameter reports only binding sites"))

(deftest bang-prefixed-letfn-multi-arity
  (is (= 2 (count (bang-bindings "(letfn [(open ([!x] !x) ([!x y] y))] (open 1))")))
      "letfn multi arity reports only binding sites"))

(deftest bang-prefixed-loop-binding
  (is (= 1 (count (bang-bindings "(loop [!open false] !open)")))
      "loop binding reports only binding sites"))

(deftest bang-prefixed-dynamic-binding
  (is (= 1 (count (bang-bindings "(binding [!open true] !open)")))
      "dynamic binding reports only binding sites"))

(deftest bang-prefixed-when-let-binding
  (is (= 1 (count (bang-bindings "(when-let [!open (find m :open)] !open)")))
      "when let binding reports only binding sites"))

(deftest bang-prefixed-if-let-binding
  (is (= 1 (count (bang-bindings "(if-let [!open (find m :open)] !open nil)")))
      "if let binding reports only binding sites"))

(deftest bang-prefixed-when-some-binding
  (is (= 1 (count (bang-bindings "(when-some [!open (:open m)] !open)")))
      "when some binding reports only binding sites"))

(deftest bang-prefixed-if-some-binding
  (is (= 1 (count (bang-bindings "(if-some [!open (:open m)] !open nil)")))
      "if some binding reports only binding sites"))

(deftest bang-prefixed-when-first-binding
  (is (= 1 (count (bang-bindings "(when-first [!open xs] !open)")))
      "when first binding reports only binding sites"))

(deftest bang-prefixed-doseq-binding
  (is (= 1 (count (bang-bindings "(doseq [!open xs] (println !open))")))
      "doseq binding reports only binding sites"))

(deftest bang-prefixed-for-binding
  (is (= 1 (count (bang-bindings "(for [!open xs] !open)")))
      "for binding reports only binding sites"))

(deftest bang-prefixed-for-let-modifier
  (is (= 1 (count (bang-bindings "(for [x xs :let [!open x] :when !open] !open)")))
      "for let modifier reports only binding sites"))

(deftest bang-prefixed-for-test-modifiers
  (is (= 0 (count (bang-bindings "(for [x xs :when !open :while !ready] x)")))
      "for test modifiers reports only binding sites"))

(deftest bang-prefixed-dotimes-binding
  (is (= 1 (count (bang-bindings "(dotimes [!open 3] (println !open))")))
      "dotimes binding reports only binding sites"))

(deftest bang-prefixed-reagent-with-let
  (is (= 1 (count (bang-bindings "(reagent.core/with-let [!open (atom false)] @!open)")))
      "reagent with let reports only binding sites"))

(deftest bang-prefixed-aliased-reagent-with-let
  (is (= 1 (count (:bang-prefixed-binding (parse idioms/group (assoc-in ns-info [:aliases "r"] "reagent.core") ["(r/with-let [!open (r/atom false)] @!open)"]))))
      "aliased reagent with let reports only binding sites"))

(deftest bang-prefixed-fn-parameter
  (is (= 1 (count (bang-bindings "(fn [!open] !open)")))
      "fn parameter reports only binding sites"))

(deftest bang-prefixed-fn-multi-arity
  (is (= 2 (count (bang-bindings "(fn ([!open] !open) ([!open value] value))")))
      "fn multi arity reports only binding sites"))

(deftest bang-prefixed-defn-parameter
  (is (= 1 (count (bang-bindings "(defn open [!value] !value)")))
      "defn parameter reports only binding sites"))

(deftest bang-prefixed-defn-private-parameter
  (is (= 1 (count (bang-bindings "(defn- open [!value] !value)")))
      "defn private parameter reports only binding sites"))

(deftest bang-prefixed-defn-multi-arity
  (is (= 2 (count (bang-bindings "(defn open ([!x] !x) ([!x y] y))")))
      "defn multi arity reports only binding sites"))

(deftest bang-prefixed-keys-destructuring
  (is (= 1 (count (bang-bindings "(let [{:keys [!open]} m] !open)")))
      "keys destructuring reports only binding sites"))

(deftest bang-prefixed-as-destructuring
  (is (= 1 (count (bang-bindings "(let [{:as !open} m] !open)")))
      "as destructuring reports only binding sites"))

(deftest bang-prefixed-vector-destructuring
  (is (= 3 (count (bang-bindings "(let [[!open & !rest :as !all] xs] !open)")))
      "vector destructuring reports only binding sites"))

(deftest bang-prefixed-or-destructuring
  (is (= 1 (count (bang-bindings "(let [{:keys [!open] :or {!open false}} m] !open)")))
      "or destructuring reports only binding sites"))

(deftest bang-prefixed-or-only-destructuring
  (is (empty? (bang-bindings "(let [{:or {!open false}} m] nil)"))
      "or key alone binds nothing"))

(deftest bang-prefixed-explicit-destructuring
  (is (= 1 (count (bang-bindings "(let [{!open :open} m] !open)")))
      "explicit destructuring reports only binding sites"))

(deftest bang-prefixed-nested-destructuring
  (is (= 3 (count (bang-bindings "(fn [{:keys [items] :as !all} [!first {:keys [!last]}]] !all)")))
      "nested destructuring reports only binding sites"))

(deftest bang-prefixed-namespaced-keys-destructuring
  (is (= 1 (count (bang-bindings "(let [{:app/keys [!open]} m] !open)")))
      "namespaced keys destructuring reports only binding sites"))

(deftest bang-prefixed-keyword-keys-destructuring
  (is (= 2 (count (bang-bindings "(let [{:keys [:!open :!ready]} m] !open)")))
      "keyword keys destructuring reports only binding sites"))

(deftest bang-prefixed-def-name
  (is (= 1 (count (bang-bindings "(def !open (atom false))")))
      "def name reports only binding sites"))

(deftest bang-prefixed-defonce-name
  (is (= 1 (count (bang-bindings "(defonce !open (atom false))")))
      "defonce name reports only binding sites"))

(deftest bang-prefixed-metadata-binding
  (is (= 1 (count (bang-bindings "(let [^String !open value] !open)")))
      "metadata binding reports only binding sites"))

(deftest bang-prefixed-metadata-def-name
  (is (= 1 (count (bang-bindings "(def ^:private !open (atom false))")))
      "metadata def name reports only binding sites"))

(deftest bang-prefixed-discarded-binding-entry
  (is (= 1 (count (bang-bindings "(let [#_!ignored !open #_false true] !open)")))
      "discarded binding entry reports only binding sites"))

(deftest bang-prefixed-ending-bang
  (is (= 0 (count (bang-bindings "(defn save-draft! [draft] draft)")))
      "ending bang reports only binding sites"))

(deftest bang-prefixed-bang-alone
  (is (= 0 (count (bang-bindings "(let [! true] !)")))
      "bang alone reports only binding sites"))

(deftest bang-prefixed-internal-bang
  (is (= 0 (count (bang-bindings "(let [not!= true] not!=)")))
      "internal bang reports only binding sites"))

(deftest bang-prefixed-keyword
  (is (= 0 (count (bang-bindings "(let [open :!open] open)")))
      "keyword reports only binding sites"))

(deftest bang-prefixed-uses
  (is (= 0 (count (bang-bindings "(do !open (!save value) @!value)")))
      "uses reports only binding sites"))

(deftest bang-prefixed-quoted
  (is (= 0 (count (bang-bindings "'(let [!open false] !open)")))
      "quoted reports only binding sites"))

(deftest bang-prefixed-quote-form
  (is (= 0 (count (bang-bindings "(quote (let [!open false] !open))")))
      "quote form reports only binding sites"))

(deftest bang-prefixed-syntax-quoted
  (is (= 0 (count (bang-bindings "`(let [!open false] ~!open)")))
      "syntax quoted reports only binding sites"))

(deftest bang-prefixed-comment-form
  (is (= 0 (count (bang-bindings "(comment (let [!open false] !open))")))
      "comment form reports only binding sites"))

(deftest bang-prefixed-discarded-form
  (is (= 0 (count (bang-bindings "#_(let [!open false] !open) nil")))
      "discarded form reports only binding sites"))

(deftest bang-prefixed-foreign-with-let
  (is (= 0 (count (bang-bindings "(lib/with-let [!open false] !open)")))
      "foreign with let reports only binding sites"))

(deftest bang-prefixed-foreign-let
  (is (= 0 (count (bang-bindings "(lib/let [!open false] !open)")))
      "foreign let reports only binding sites"))

(deftest bang-prefixed-body-vector
  (is (= 0 (count (bang-bindings "(fn [] [!open])")))
      "symbol anywhere in the form blocks the candidate"))

(deftest bang-prefixed-initializer-keyword
  (is (= 0 (count (bang-bindings "(let [open {:!open true}] open)")))
      "initializer keyword reports only binding sites"))

(deftest bang-prefixed-destructuring-lookup
  (is (= 0 (count (bang-bindings "(let [{open !lookup} m] open)")))
      "destructuring lookup reports only binding sites"))

(deftest bang-prefixed-or-default-use
  (is (= 0 (count (bang-bindings "(let [{:keys [open] :or {open !default}} m] open)")))
      "or default use reports only binding sites"))

(deftest bang-prefixed-plain-hint
  (is (= "Name it `open`." (:hint (first (bang-bindings "(let [!open false] !open)"))))
      "unbound plain name is the suggested name"))

(deftest bang-prefixed-body-checks-whole-arities
  (is (= ["`step` is already bound; pick another name." "`step` is already bound; pick another name."]
         (mapv :hint (bang-bindings "(fn ([!step] !step) ([!step extra] (let [step nil] !step)))")))
      "symbol anywhere in the form blocks the candidate"))

(deftest bang-prefixed-body-empty-later-arity
  (is (= "`step` is already bound; pick another name."
         (:hint (first (bang-bindings "(fn ([!step] (let [step nil] !step)) ([!step extra]))"))))
      "symbol anywhere in the form blocks the candidate"))

(deftest bang-prefixed-body-letfn-name-after-parameter
  (is (= "`step` is already bound; pick another name."
         (:hint (second (bang-bindings "(letfn [(f [!step] nil) (!step [] (let [step nil] !step))] nil)"))))
      "symbol anywhere in the form blocks the candidate"))

(deftest bang-prefixed-body-global-name-across-arities
  (is (= "`step` is already bound; pick another name."
         (:hint (first (bang-bindings "(defn !step ([] nil) ([value] (let [step nil] (!step))))"))))
      "symbol anywhere in the form blocks the candidate"))

(deftest bang-prefixed-body-checks-whole-letfn-functions
  (is (= ["`step` is already bound; pick another name." "`step` is already bound; pick another name."]
         (mapv :hint (bang-bindings "(letfn [(!step [] (!step)) (other [!step] (let [step nil] !step))] nil)")))
      "symbol anywhere in the form blocks the candidate"))

(deftest bang-prefixed-body-checks-whole-letfn-parameters
  (is (= ["`step` is already bound; pick another name." "`step` is already bound; pick another name."]
         (mapv :hint (bang-bindings "(letfn [(a [!step] !step) (b [!step] (let [step nil] !step))] nil)")))
      "symbol anywhere in the form blocks the candidate"))

(deftest bang-prefixed-body-checks-whole-fn-name-and-parameter
  (is (= ["`step` is already bound; pick another name." "`step` is already bound; pick another name."]
         (mapv :hint (bang-bindings "(fn !step [!step] (let [step nil] !step))")))
      "symbol anywhere in the form blocks the candidate"))

(deftest bang-prefixed-body-includes-named-fn-declaration
  (is (= "`step` is already bound; pick another name."
         (:hint (first (bang-bindings "(let [!step nil] (let [step nil] (fn !step [] nil)))"))))
      "symbol anywhere in the form blocks the candidate"))

(deftest bang-prefixed-body-includes-def-declaration
  (is (= "`step` is already bound; pick another name."
         (:hint (first (bang-bindings "(let [!step nil] (let [step nil] (def !step 1)))"))))
      "symbol anywhere in the form blocks the candidate"))

(deftest bang-prefixed-body-includes-defonce-declaration
  (is (= "`step` is already bound; pick another name."
         (:hint (first (bang-bindings "(let [!step nil] (let [step nil] (defonce !step 1)))"))))
      "symbol anywhere in the form blocks the candidate"))

(deftest bang-prefixed-body-includes-defn-declaration
  (is (= "`step` is already bound; pick another name."
         (:hint (first (bang-bindings "(let [!step nil] (let [step nil] (defn !step [] nil)))"))))
      "symbol anywhere in the form blocks the candidate"))

(deftest bang-prefixed-body-includes-letfn-declaration
  (is (= "`step` is already bound; pick another name."
         (:hint (first (bang-bindings "(let [!step nil] (let [step nil] (letfn [(!step [] nil)] nil)))"))))
      "symbol anywhere in the form blocks the candidate"))

(deftest bang-prefixed-body-includes-binding-declaration
  (is (= "`step` is already bound; pick another name."
         (:hint (first (bang-bindings "(let [!step nil] (let [step nil] (let [!step nil] nil)))"))))
      "symbol anywhere in the form blocks the candidate"))

(deftest bang-prefixed-body-includes-parameter-declaration
  (is (= "`step` is already bound; pick another name."
         (:hint (first (bang-bindings "(let [!step nil] (let [step nil] (fn [!step] nil)))"))))
      "symbol anywhere in the form blocks the candidate"))

(deftest bang-prefixed-body-conservative-destructuring-default
  (is (= "`step` is already bound; pick another name."
         (:hint (first (bang-bindings "(let [!step :outer] (let [{:keys [step] :or {step !step}} {}] step))"))))
      "symbol anywhere in the form blocks the candidate"))

(deftest bang-prefixed-body-possible-as-thread-shadow
  (is (= "`step` is already bound; pick another name."
         (:hint (first (bang-bindings "(let [!step :outer] (as-> !step value (let [step :inner] !step)))"))))
      "symbol anywhere in the form blocks the candidate"))

(deftest bang-prefixed-body-possible-unknown-feature-shadow
  (is (= "`step` is already bound; pick another name."
         (:hint (first (bang-bindings
                        "(let [!step :outer] (let [#?@(:unknown [!step :inner] :cljs [])] (let [step :inner] !step)))"))))
      "symbol anywhere in the form blocks the candidate"))

(deftest bang-prefixed-body-possible-union-shadow
  (is (= "`step` is already bound; pick another name."
         (-> (str "(let [!step :outer] (let [a #?(:a !step :cljs nil) b #?(:b nil :cljs nil) "
                  "c #?(:c nil :cljs nil) d #?(:d nil :cljs nil)] (let [step :inner] !step)))")
             bang-bindings first :hint))
      "symbol anywhere in the form blocks the candidate"))

(deftest bang-prefixed-body-possible-destructuring-shadow-in-default
  (is (= "`step` is already bound; pick another name."
         (:hint (first (bang-bindings
                        "(let [!step :outer] (let [{:keys [!step] :or {!step (let [step :inner] !step)}} {}] !step))"))))
      "symbol anywhere in the form blocks the candidate"))

(deftest bang-prefixed-body-possible-parameter-shadow-in-default
  (is (= "`step` is already bound; pick another name."
         (:hint (first (bang-bindings
                        "(let [!step :outer] (fn [{:keys [!step] :or {!step (let [step :inner] !step)}}] !step))"))))
      "symbol anywhere in the form blocks the candidate"))

(deftest bang-prefixed-body-rebinds-parameter-key
  (let [code "(defn advance [{:keys [!step]} change]
                (let [step (merge @!step change)]
                  (reset! !step step)))"]
    (is (= (str "`step` is already bound; pick another name."
                " It also renames the key `:!step`; rename it where the map is built.")
           (-> code bang-bindings first :hint))
        "symbol anywhere in the form blocks the candidate")))

(deftest bang-prefixed-body-binding-after-last-use
  (is (= "`step` is already bound; pick another name."
         (:hint (first (bang-bindings "(let [!step (atom {})] @!step (let [step {}] step))"))))
      "symbol anywhere in the form blocks the candidate"))

(deftest bang-prefixed-body-clash-keeps-ref-suffix
  (is (= "Name it `root-ref`: it holds a ref."
         (:hint (first (bang-bindings "(let [!root (react/createRef)] (let [root nil] [root !root]))"))))
      "ref suffix is absent from the whole form"))

(deftest bang-prefixed-body-rebinds-destructured-key
  (is (= (str "`source` is already bound; pick another name."
              " It also renames the key `:!source`; rename it where the map is built.")
         (:hint (first (bang-bindings "(let [{:keys [!source]} data] (let [source @!source] [source !source]))"))))
      "symbol anywhere in the form blocks the candidate"))

(deftest bang-prefixed-body-binding-in-sibling-branch
  (is (= "`step` is already bound; pick another name."
         (:hint (first (bang-bindings "(let [!step (atom {})] (if ready? @!step (let [step {}] step)))"))))
      "symbol anywhere in the form blocks the candidate"))

(deftest bang-prefixed-body-rebinds-fn-parameter
  (is (= "`step` is already bound; pick another name."
         (:hint (first (bang-bindings "(fn [!step] (let [step @!step] (reset! !step step)))"))))
      "symbol anywhere in the form blocks the candidate"))

(deftest bang-prefixed-body-rebinds-ref-suffix
  (is (= "`root-ref` is already bound; pick another name."
         (:hint (first (bang-bindings "(let [!root (react/createRef)] (let [root-ref nil] [root-ref !root]))"))))
      "symbol anywhere in the form blocks the candidate"))

(deftest bang-prefixed-body-binding-in-own-initializer
  (is (= "`step` is already bound; pick another name."
         (:hint (first (bang-bindings "(let [!step (atom {})] (let [step @!step] step))"))))
      "symbol anywhere in the form blocks the candidate"))

(deftest bang-prefixed-body-binding-in-later-initializer
  (is (= "`step` is already bound; pick another name."
         (:hint (first (bang-bindings "(let [!step (atom {})] (let [step {} value @!step] [step value]))"))))
      "symbol anywhere in the form blocks the candidate"))

(deftest bang-prefixed-body-rebinds-callback-parameter
  (is (= "`step` is already bound; pick another name."
         (:hint (first (bang-bindings "(let [!step (atom {})] (fn [step] [step @!step]))"))))
      "symbol anywhere in the form blocks the candidate"))

(deftest bang-prefixed-body-rebinds-letfn-name
  (is (= "`step` is already bound; pick another name."
         (:hint (first (bang-bindings "(let [!step (atom {})] (letfn [(step [] @!step)] (step)))"))))
      "symbol anywhere in the form blocks the candidate"))

(deftest bang-prefixed-body-rebinds-global-name
  (is (= "`step` is already bound; pick another name."
         (:hint (first (bang-bindings "(defn !step [] (let [step nil] [step (!step)]))"))))
      "symbol anywhere in the form blocks the candidate"))

(deftest bang-prefixed-body-rebinds-named-fn
  (is (= "`step` is already bound; pick another name."
         (:hint (first (bang-bindings "(fn !step [] (let [step nil] [step (!step)]))"))))
      "symbol anywhere in the form blocks the candidate"))

(deftest bang-prefixed-body-shadowed-bang-use
  (is (= "`step` is already bound; pick another name."
         (:hint (first (bang-bindings "(fn [!step] (let [step nil !step nil] [step !step]))"))))
      "symbol anywhere in the form blocks the candidate"))

(deftest bang-prefixed-body-use-before-bang-binding
  (is (= "`step` is already bound; pick another name."
         (:hint (first (bang-bindings "(let [!step (let [step nil] [step !step])] @!step)"))))
      "symbol anywhere in the form blocks the candidate"))

(deftest bang-prefixed-body-unevaluated-bang-use
  (doseq [body ["'!step" "(quote !step)" "(comment !step)" "#_!step nil"]]
    (is (= "`step` is already bound; pick another name."
           (-> (str "(let [!step nil] (let [step nil] " body "))") bang-bindings first :hint))
        "symbol anywhere in the form blocks the candidate")))

(deftest bang-prefixed-body-case-constant-bang-use
  (is (= "`step` is already bound; pick another name."
         (:hint (first (bang-bindings "(let [!step nil] (let [step nil] (case value !step step nil)))"))))
      "symbol anywhere in the form blocks the candidate"))

(deftest bang-prefixed-body-qualified-bang-use
  (is (= "`step` is already bound; pick another name."
         (:hint (first (bang-bindings "(let [!step nil] (let [step nil] [step app/!step]))"))))
      "symbol anywhere in the form blocks the candidate"))

(deftest bang-prefixed-body-partial-platform-shadowing
  (is (= "`step` is already bound; pick another name."
         (:hint (first (bang-bindings "(fn [!step] (let [#?@(:clj [!step nil] :cljs [step nil])] !step))"))))
      "symbol anywhere in the form blocks the candidate"))

(deftest bang-prefixed-body-clash-only-on-shadowed-platform
  (is (= "`step` is already bound; pick another name."
         (:hint (first (bang-bindings "(fn [!step] (let [#?@(:clj [step nil !step nil] :cljs [])] !step))"))))
      "symbol anywhere in the form blocks the candidate"))

(deftest bang-prefixed-body-shared-clash-with-partial-shadowing
  (is (= "`step` is already bound; pick another name."
         (:hint (first (bang-bindings "(fn [!step] (let [step nil #?@(:clj [!step nil] :cljs [])] [step !step]))"))))
      "symbol anywhere in the form blocks the candidate"))

(deftest bang-prefixed-body-if-let-else-use
  (is (= "`step` is already bound; pick another name."
         (:hint (first (bang-bindings "(let [!step nil] (if-let [step value] step !step))"))))
      "symbol anywhere in the form blocks the candidate"))

(deftest bang-prefixed-body-clash-preserves-finding
  (let [code "(defn advance [!step] (let [step nil] [step !step]))"]
    (is (= {:type :bang-prefixed-binding
            :kw '!step
            :form code
            :binding-form "!step"
            :file "views.cljs"
            :row 1
            :col 16
            :test "advance"}
           (-> code bang-bindings first (dissoc :hint)))
        "body clash preserves finding data")
    (is (= #{{:rule :bang-prefixed-binding
              :file "views.cljs"
              :test "advance"
              :form "!step"
              :kind '!step}}
           (bang-identities code))
        "body clash preserves baseline identity")))

(deftest bang-prefixed-same-form-clash
  (is (= "`open` is already bound; pick another name."
         (:hint (first (bang-bindings "(let [open false !open (atom false)] !open)"))))
      "atom initializer clash asks for another name"))

(deftest bang-prefixed-use-ref-clash
  (is (= "Name it `open-ref`: it holds a ref."
         (:hint (first (bang-bindings "(fn [open] (let [!open (hooks/use-ref nil)] !open))"))))
      "use-ref initializer suggests a ref name on an enclosing clash"))

(deftest bang-prefixed-use-ref-hint
  (is (= "Name it `answer-ref`: it holds a ref."
         (:hint (first (bang-bindings "(let [!answer (use-ref nil)] [:div {:ref !answer}])"))))
      "use-ref initializer suggests a ref name without a clash"))

(deftest bang-prefixed-create-ref-hint
  (is (= "Name it `root-ref`: it holds a ref."
         (:hint (first (bang-bindings "(let [!root (react/createRef)] !root)"))))))

(deftest bang-prefixed-ref-callback-hint
  (is (= "Name it `root-ref`: it holds a ref."
         (:hint (first (bang-bindings "(let [!root (atom nil)] [:div {:ref #(reset! !root %)}])"))))
      "atom filled by a ref callback holds a ref"))

(deftest bang-prefixed-ref-prop-hint
  (is (= "Name it `input-ref`: it holds a ref."
         (:hint (first (bang-bindings "(let [!input (atom nil)] [:input {:ref !input}])"))))))

(deftest bang-prefixed-ref-in-other-prop-keeps-plain-name
  (is (= "Name it `open`."
         (:hint (first (bang-bindings "(let [!open (atom false)] [:div {:on-click #(swap! !open not)}])"))))
      "atom used outside a ref prop keeps the plain name"))

(deftest bang-prefixed-question-mark-clash
  (is (= "`open?` is already bound; pick another name."
         (:hint (first (bang-bindings "(let [open? false !open? (atom false)] @!open?)"))))
      "question-mark name clash asks for another name"))

(deftest bang-prefixed-keys-entry-hint
  (is (= "Name it `source`. It also renames the key `:!source`; rename it where the map is built."
         (:hint (first (bang-bindings "(fn [{:keys [!source]}] !source)"))))))

(deftest bang-prefixed-keys-entry-with-metadata-hint
  (is (= "Name it `source`. It also renames the key `:!source`; rename it where the map is built."
         (:hint (first (bang-bindings "(fn [{:keys [^js !source]}] !source)"))))))

(deftest bang-prefixed-syms-entry-hint
  (is (= "Name it `source`. It also renames the key `'!source`; rename it where the map is built."
         (:hint (first (bang-bindings "(fn [{:syms [!source]}] !source)"))))))

(deftest bang-prefixed-strs-entry-hint
  (is (= "Name it `source`. It also renames the key `\"!source\"`; rename it where the map is built."
         (:hint (first (bang-bindings "(fn [{:strs [!source]}] !source)"))))))

(deftest bang-prefixed-vector-destructuring-has-no-key-note
  (is (= "Name it `source`."
         (:hint (first (bang-bindings "(fn [[!source]] !source)"))))))

(deftest bang-prefixed-generic-clash
  (is (= "`open` is already bound; pick another name."
         (:hint (first (bang-bindings "(fn [open !open] !open)"))))
      "parameter clash asks for another name"))

(deftest bang-prefixed-enclosing-clash
  (is (= "`open` is already bound; pick another name."
         (:hint (first (bang-bindings "(let [open false] (let [!open true] !open))"))))
      "enclosing binding prevents suggesting its name"))

(deftest bang-prefixed-finding-location
  (is (= {:type :bang-prefixed-binding
          :kw '!open
          :form "(let [!open false] !open)"
          :binding-form "!open false"
          :file "views.cljs"
          :row 2
          :col 9
          :hint "Name it `open`."
          :test "widget"}
         (first (bang-bindings "(defn widget []\n  (let [!open false] !open))")))
      "finding points at the name and carries its enclosing definition"))

(deftest bang-prefixed-no-test-name
  (is (not (contains? (first (bang-bindings "(let [!open false] !open)")) :test))
      "top-level expression has no test name"))

(deftest bang-prefixed-multiple-binding-sites
  (is (= ['!open '!ready] (mapv :kw (bang-bindings "(let [!open false !ready true] [!open !ready !open])")))
      "each binding is reported once"))

(deftest bang-prefixed-empty-binding-form
  (is (empty? (bang-bindings "(let []) (fn []) (def)"))
      "empty forms have no binding to report"))

(deftest bang-prefixed-fn-literal
  (is (= ['!open] (mapv :kw (bang-bindings "#(let [!open false] !open)")))
      "binding form directly inside fn literal reports its binding"))

(deftest bang-prefixed-reader-conditional-keys
  (doseq [entry [":keys" ":syms" ":strs"]]
    (is (empty? (:bang-prefixed-binding
                 (parse idioms/group ns-info "views.cljc"
                        [(str "(let [{" entry " [#?(:clj a :cljs b)]} {}] nil)")])))
        "plain names in both written branches are readable")
    (is (= #{'!a '!b}
           (->> (parse idioms/group ns-info "views.cljc"
                       [(str "(let [{" entry " [#?(:clj !a :cljs !b)]} {}] nil)")])
                :bang-prefixed-binding
                (map :kw)
                set))
        "both written branches contribute destructured names")))

(deftest bang-prefixed-unexpected-binding-shapes
  (doseq [code ["(let [{:keys [nil 1 \"text\" [] #tag value]} {}] nil)"
                "(let [{:as} {}] nil)"
                "(let [{:or nil} {}] nil)"
                "(let [#tag !value nil] nil)"
                "(let [nil nil] nil)"
                "(fn nil [!body])"
                "(fn :unexpected [!body])"]]
    (is (empty? (bang-bindings code))
        "unreadable binding shapes are skipped")))

(deftest bang-prefixed-fn-name
  (is (= ['!go] (mapv :kw (bang-bindings "(fn !go [] !go)")))
      "optional fn name is reported once"))

(deftest bang-prefixed-defn-name
  (is (= ['!go] (mapv :kw (bang-bindings "(defn !go [] true)")))
      "defn name is reported"))

(deftest bang-prefixed-defn-private-name
  (is (= ['!go] (mapv :kw (bang-bindings "(defn- !go [] true)")))
      "defn private name is reported"))

(deftest bang-prefixed-function-preamble
  (doseq [code ["(defn open \"Open.\" [!value] !value)"
                "(defn open \"Open.\n\n  More.\" [!value] !value)"
                "(defn open {:private true} [!value] !value)"
                "(defn open \"Open.\" {:private true} ([!value] !value))"]]
    (is (= ['!value] (mapv :kw (bang-bindings code)))
        "docstrings and attribute maps before parameters bind nothing")))

(deftest bang-prefixed-reader-conditional-parameter-vectors
  (is (= ['!x '!y]
         (mapv :kw (bang-bindings "(fn #?(:clj [!x] :cljs [!y]) nil)")))
      "conditional parameter vectors contribute both written branches")
  (is (empty? (bang-bindings "(fn #?(:clj [] :cljs []) [!body])"))
      "body vector after conditional parameters binds nothing"))

(deftest bang-prefixed-reader-conditional-arities
  (is (= ['!x '!y '!z]
         (mapv :kw (bang-bindings "(fn #?(:clj ([!x] nil) :cljs ([!y] nil)) ([!z extra] nil))")))
      "conditional whole arities and following arities contribute parameters")
  (is (empty? (bang-bindings "(fn #?(:clj ([] [!body]) :cljs ([] [!other])))"))
      "body vectors inside conditional arities bind nothing"))

(deftest bang-prefixed-namespaced-map-destructuring
  (is (= ['!x] (mapv :kw (bang-bindings "(let [#:app{:keys [!x]} {:app/!x 1}] !x)")))
      "namespaced map wrapper preserves destructured bindings"))

(deftest bang-prefixed-spliced-binding-pairs
  (is (= ['!a '!b '!c]
         (mapv :kw (bang-bindings "(let [#?@(:clj [!a 1] :cljs [!b 2]) !c 3] nil)")))
      "splice branches and following bindings retain their pairing"))

(deftest bang-prefixed-spliced-initializer-uses
  (is (empty? (bang-bindings "(let [#?@(:clj [a !source] :cljs [b !other])] nil)"))
      "initializer uses inside splice branches bind nothing"))

(deftest bang-prefixed-case-constant
  (is (empty? (bang-bindings "(case (quote (let [!a 1])) ((let [!a 1])) true false)"))
      "binding forms inside case constants are data"))

(deftest bang-prefixed-metadata-keys-clash
  (is (= "`open` is already bound; pick another name. It also renames the key `:!open`; rename it where the map is built."
         (:hint (first (bang-bindings "(let [{:keys [^String open !open]} {}] [open !open])"))))
      "metadata wrapped key name prevents a conflicting suggestion"))

(deftest bang-prefixed-metadata-in-keys
  (is (= ['!open] (mapv :kw (bang-bindings "(fn [{:keys [^String !open]}] !open)")))
      "metadata in keys keeps the binding token"))

(deftest bang-prefixed-reader-conditional-parameter
  (is (= ['!server '!client] (mapv :kw (bang-bindings "(fn [#?(:clj !server :cljs !client)] nil)")))
      "both written reader branches bind names"))

(deftest discarded-case-result-is-left-alone
  (is (every? empty? (vals (parse ["(case x #_#_13 (when (not x) x) 27 :escape true)"])))
      "discarded case result never reaches the candidate checks"))

(deftest bang-prefixed-multiple-map-bindings
  (is (= #{'!first '!second '!third}
         (set (map :kw (bang-bindings "(let [{!first :first !second :second !third :third} m] !first)"))))
      "every explicit map entry contributes its binding"))

(deftest bang-prefixed-multiple-default-keys
  (is (= ['!first '!second]
         (mapv :kw (bang-bindings "(let [{:keys [!first !second] :or {!first false !second true}} m] nil)")))
      "default keys add no finding to their bindings"))

(deftest bang-prefixed-conditional-default-keeps-binding-site
  (is (= [[1 15]]
         (mapv (juxt :row :col) (bang-bindings "(let [{:keys [!x] :or #?(:clj {!x 0} :cljs {!x 1})} {}] !x)")))
      "conditional default reports binding token once"))

(deftest bang-prefixed-merge-keeps-platform-clash
  (is (= ["`open` is already bound; pick another name."]
         (mapv :hint (bang-bindings "(fn [!open #?(:clj open :cljs other)] @!open)")))
      "clash on one platform keeps clash hint"))

(deftest bang-prefixed-merge-keeps-later-platform-clash
  (is (= ["`open` is already bound; pick another name."]
         (mapv :hint (bang-bindings "(fn [!open #?(:clj other :cljs open)] @!open)")))
      "clash on later platform keeps clash hint"))

(deftest bang-prefixed-keys-symbol-is-a-local
  (is (empty? (bang-bindings "(fn [{keys [!lookup]}] keys)"))
      "symbol named keys binds a local and its lookup expression binds nothing"))

(deftest bang-prefixed-def-initializer-clash
  (is (= "`open` is already bound; pick another name."
         (:hint (first (bang-bindings "(let [open false] (def !open \"State.\" (atom false)))"))))
      "def initializer follows its name and optional docstring"))

(deftest bang-prefixed-other-call-initializer-clash
  (is (= "`open` is already bound; pick another name."
         (:hint (first (bang-bindings "(let [open false !open (load-value)] !open)"))))
      "ordinary call initializer does not suggest a ref name"))

(deftest bang-prefixed-vector-initializer-clash
  (is (= "`open` is already bound; pick another name."
         (:hint (first (bang-bindings "(let [open false !open [atom false]] !open)"))))
      "vector starting with atom does not suggest a ref name"))

(deftest bang-prefixed-trailing-bang-local
  (is (empty? (bang-bindings "(let [save-draft! persist] (save-draft! draft))"))
      "trailing bang on a local binding is left alone"))

(deftest bang-prefixed-partial-reader-splice
  (is (= ['!a '!b '!c]
         (mapv :kw (bang-bindings "(let [#?@(:clj [!a] :cljs [!b]) 1 !c 2] nil)")))
      "partial splice preserves following binding pairs"))

(deftest bang-prefixed-spliced-map-lookup-values
  (let [findings (bang-bindings "(fn [!key] (let [{#?@(:clj [a !key] :cljs [b !key])} {}] nil))")]
    (is (= [['!key 1 6]] (mapv (juxt :kw :row :col) findings))
        "parameter is reported once and map lookup values bind nothing")))

(deftest bang-prefixed-metadata-binding-container
  (is (= ['!x] (mapv :kw (bang-bindings "(let ^:marked [!x 1] !x)")))
      "metadata on binding vector preserves its pairs"))

(deftest bang-prefixed-metadata-keys-container
  (is (= ['!x] (mapv :kw (bang-bindings "(let [{:keys ^:marked [!x]} {}] !x)")))
      "metadata on keyed name vector preserves its names"))

(deftest bang-prefixed-conditional-binding-container
  (is (= ['!a '!b]
         (mapv :kw (bang-bindings "(let #?(:clj [!a 1] :cljs [!b 2]) nil)")))
      "conditional binding vector reports both written branches"))

(deftest bang-prefixed-conditional-keyed-name-container
  (doseq [entry [":keys" ":syms" ":strs"]]
    (is (= ['!a '!b]
           (mapv :kw (bang-bindings (str "(let [{" entry " #?(:clj [!a] :cljs [!b])} {}] nil)"))))
        "conditional keyed name vector reports both written branches")))

(deftest bang-prefixed-conditional-letfn-entry
  (is (= ['!a '!x '!b '!y]
         (mapv :kw (bang-bindings "(letfn [#?(:clj (!a [!x] !x) :cljs (!b [!y] !y))] nil)")))
      "conditional letfn entry reports both names and their parameters"))

(deftest bang-prefixed-conditional-function-name
  (doseq [head ["fn" "defn" "defn-"]]
    (is (= ['!foo '!bar '!x]
           (mapv :kw (bang-bindings (str "(" head " #?(:clj !foo :cljs !bar) [!x] nil)"))))
        "conditional function names preserve following parameters")))

(deftest bang-prefixed-conditional-function-docstring
  (is (= ['!x]
         (mapv :kw (bang-bindings "(defn f #?(:clj \"Doc.\" :cljs \"Doc.\") [!x] nil)")))
      "conditional docstring preserves following parameters once"))

(deftest bang-prefixed-enclosing-metadata-key-clash
  (is (= "`open` is already bound; pick another name."
         (:hint (first (bang-bindings "(let [{:keys [^String open]} {}] (let [!open (atom open)] @!open))"))))
      "enclosing metadata wrapped key prevents a conflicting suggestion"))

(deftest bang-prefixed-conditional-function-attributes
  (is (= ['!x]
         (mapv :kw (bang-bindings "(defn f #?(:clj {:private true} :cljs {:export true}) [!x] nil)")))
      "conditional attributes preserve following parameters once"))

(deftest bang-prefixed-spliced-letfn-entries
  (is (= ['!a '!x '!b '!y '!c '!z]
         (mapv :kw (bang-bindings "(letfn [#?@(:clj [(!a [!x] !x)] :cljs [(!b [!y] !y)]) (!c [!z] !z)] nil)")))
      "spliced declarations and following entry retain their names and parameters"))

(deftest bang-prefixed-projection-preserves-positions
  (let [findings (bang-bindings "(defn f\n  #?(:clj [!same] :cljs [!same])\n  nil)")]
    (is (= [['!same 2 12] ['!same 2 26]] (mapv (juxt :kw :row :col) findings))
        "same spelling at different written positions produces separate findings")
    (is (= #{"(defn f #?(:clj [!same] :cljs [!same]) nil)"} (set (map :form findings)))
        "finding retains original conditional source")))

(deftest bang-prefixed-plain-bindings-skip-projection
  (with-redefs [parser/clj-view (fn [_] (throw (ex-info "unexpected clj projection" {})))
                parser/cljs-view (fn [_] (throw (ex-info "unexpected cljs projection" {})))]
    (is (= ['!x] (mapv :kw (bang-bindings "(defn f [!x] #?(:clj 1 :cljs 2))")))
        "conditional in function body does not project its bindings")))

(deftest bang-prefixed-projected-enclosing-clash
  (let [findings (bang-bindings "(let [open false] (fn #?(:clj [!open] :cljs [!other]) nil))")]
    (is (= ["`open` is already bound; pick another name." "Name it `other`."] (mapv :hint findings))
        "projected parameters retain enclosing scope")))

(deftest metadata-keyed-locals-hide-core-idioms
  (doseq [[rule local code]
          [[:nested-call-chain "filter" "(set (filter g (map h xs)))"]
           [:cond-else-nil "cond" "(cond ready :yes :else nil)"]
           [:negated-test "not" "(if (not ready) :yes :no)"]
           [:into-empty "into" "(into [] (map f xs))"]
           [:plus-minus-one "inc" "(+ x 1)"]
           [:negated-equality "not=" "(not (= x y))"]
           [:unconditional-cond-threading "cond->" "(cond-> x true inc)"]
           [:vec-of-map-filter "mapv" "(vec (map f xs))"]
           [:bang-prefixed-binding "let" "(let [!x 1] !x)"]]]
    (is (= 1 (count (get (parse [code]) rule)))
        "unshadowed core call produces its finding")
    (is (empty? (get (parse [(str "(fn [{:keys [^:outer ^String " local "]}] " code ")")]) rule))
        "metadata wrapped keyed local prevents a core rewrite")))

(deftest bang-prefixed-conditional-later-arity
  (is (= ['!a '!b '!c]
         (mapv :kw (bang-bindings "(fn ([!a] nil) #?(:clj ([!b x] nil) :cljs ([!c x] nil)))")))
      "conditional after plain arity contributes parameters from both branches"))

(deftest bang-prefixed-spliced-later-arities
  (is (= ['!a '!b '!c]
         (mapv :kw (bang-bindings "(fn ([!a] nil) #?@(:clj [([!b x] nil)] :cljs [([!c x] nil)]))")))
      "spliced arities after plain arity contribute both branches"))

(deftest bang-prefixed-conditional-def-name
  (is (= ['!a '!b]
         (mapv :kw (bang-bindings "(def #?(:clj !a :cljs !b) (atom false))")))
      "conditional def name reports both written branches"))

(deftest bang-prefixed-conditional-arity-parameters
  (is (= ['!a '!b '!c]
         (mapv :kw (bang-bindings "(fn ([#?(:clj !a :cljs !b)] nil) ([!c x] nil))")))
      "conditional inside first arity parameters preserves later plain arity"))

(deftest bang-prefixed-conditional-parameters-after-preamble
  (doseq [preamble ["{:private true}" "\"Doc.\"" "\"Doc.\n\nMore.\""]]
    (is (= ['!a '!b]
           (mapv :kw (bang-bindings (str "(defn f " preamble " [#?(:clj !a :cljs !b)] nil)"))))
        "plain attributes and docstrings allow conditional parameters after them")))

(deftest bang-prefixed-plain-arities-skip-projection
  (with-redefs [parser/clj-view (fn [_] (throw (ex-info "unexpected clj projection" {})))
                parser/cljs-view (fn [_] (throw (ex-info "unexpected cljs projection" {})))]
    (is (= ['!x '!y]
           (mapv :kw (bang-bindings "(fn ([!x] #?(:clj 1 :cljs 2)) ([!y extra] nil))")))
        "conditional in arity body does not project parameters")))

(deftest bang-prefixed-metadata-arities
  (is (= ['!x '!y]
         (mapv :kw (bang-bindings "(fn ^:marked ([!x] nil) ^:marked ([!y extra] nil))")))
      "metadata wrapped arities preserve their parameter containers"))

(deftest bang-prefixed-suffixed-name-clashes
  (doseq [[code hint]
          [["(let [root-ref :existing !root (react/createRef)] [root-ref !root])"
            "`root-ref` is already bound; pick another name."]
           ["(fn [root-ref] (let [!root (react/createRef)] !root))"
            "`root-ref` is already bound; pick another name."]
           ["(fn [{:keys ^:marked [root-ref !root]}] [:div {:ref !root}])"
            (str "`root-ref` is already bound; pick another name."
                 " It also renames the key `:!root`; rename it where the map is built.")]
           ["(let [!root (react/createRef) value root-ref] [value !root])"
            "`root-ref` is already bound; pick another name."]
           ["(let [!root (react/createRef)] !root)" "Name it `root-ref`: it holds a ref."]]]
    (is (= hint (-> code bang-bindings first :hint))
        "suggested suffix is absent from the whole form and enclosing bindings")))

(deftest bang-prefixed-ref-props-context
  (doseq [code ["(let [!id 42] [:div {:data {:ref !id}}])"
                "(let [!id 42] {:ref !id})"
                "(let [!id 42] [:div :child {:ref !id}])"
                "(let [!id 42] [42 {:ref !id}])"]]
    (is (= "Name it `id`." (-> code bang-bindings first :hint))
        "unrelated maps and child maps do not count as ref props"))
  (is (= "Name it `id-ref`: it holds a ref."
         (:hint (first (bang-bindings "(let [!id nil] [component {:ref !id}])"))))
      "symbol component accepts ref props"))

(deftest bang-prefixed-ref-use-shadowing
  (is (= ["Name it `root`." "Name it `root-ref`: it holds a ref."]
         (mapv :hint (bang-bindings "(fn [!root] (let [!root (react/createRef)] [:div {:ref !root}]))")))
      "shadowing binding owns the ref use")
  (is (= "Name it `root`."
         (:hint (first (bang-bindings "(fn [!root] [:div {:ref (fn [!root] !root)}])"))))
      "callback parameter shadows the outer binding")
  (is (= "Name it `root-ref`: it holds a ref."
         (:hint (first (bang-bindings "(fn [!root] (let [other nil] [:div {:ref !root}]))"))))
      "intervening binding of another name keeps the ref use"))

(deftest bang-prefixed-unevaluated-ref-uses
  (doseq [body ["#_[:div {:ref !root}] !root"
                "'[:div {:ref !root}]"
                "`[:div {:ref ~!root}]"
                "(quote [:div {:ref !root}])"
                "(comment [:div {:ref !root}])"
                "[:div {:ref (quote !root)}]"
                "[:div {:ref (comment !root)}]"]]
    (is (= "Name it `root`." (-> (str "(let [!root 42] " body ")") bang-bindings first :hint))
        "discarded quoted and comment bodies add no ref use")))

(deftest bang-prefixed-effective-destructured-key
  (doseq [[binding key]
          [["{:foo/keys [!source]}" ":foo/!source"]
           ["{:keys [foo/!source]}" ":foo/!source"]
           ["#:foo{:keys [!source]}" ":foo/!source"]
           ["{:foo/syms [!source]}" "'foo/!source"]
           ["{:syms [foo/!source]}" "'foo/!source"]
           ["#:foo{:syms [!source]}" "'foo/!source"]
           ["{:foo/strs [!source]}" "\"!source\""]
           ["{:strs [foo/!source]}" "\"foo/!source\""]
           ["#:foo{:strs [!source]}" "\"!source\""]]]
    (is (= (str "Name it `source`. It also renames the key `" key "`; rename it where the map is built.")
           (-> (str "(fn [" binding "] !source)") bang-bindings first :hint))
        "key note preserves effective lookup key")))

(deftest bang-prefixed-metadata-key-vector-hint
  (doseq [binding ["{:keys ^:marked [!source]}"
                   "{:keys ^:outer ^:inner [^:entry !source]}"
                   "^:map {:keys ^:marked [!source]}"]]
    (is (= "Name it `source`. It also renames the key `:!source`; rename it where the map is built."
           (-> (str "(fn [" binding "] !source)") bang-bindings first :hint))
        "metadata on container and entries preserves the key note")))

(deftest bang-prefixed-destructuring-marker-position
  (doseq [marker [":keys" ":syms" ":strs"]]
    (is (= "Name it `source`."
           (-> (str "(fn [{x " marker " [!source] :items}] !source)") bang-bindings first :hint))
        "lookup value preceding a vector is not a destructuring marker")))

(deftest bang-prefixed-merge-keeps-platform-ref-hint
  (doseq [code ["(let [!root #?(:clj nil :cljs (react/createRef))] !root)"
                "(let [!root #?(:clj (react/createRef) :cljs nil)] !root)"]]
    (is (= ["Name it `root-ref`: it holds a ref."] (mapv :hint (bang-bindings code)))
        "ref initializer on either platform beats the plain hint"))
  (is (= ["`root-ref` is already bound; pick another name."]
         (mapv :hint (bang-bindings
                      "(let [#?@(:clj [root-ref nil] :cljs []) !root (react/createRef)] !root)")))
      "clash hint beats a ref hint from another platform"))

(deftest bang-prefixed-ref-uses-collected-once
  (let [body (str "[" (str/join " " (range 200)) "]")
        bindings (str/join " " (map #(str "!x" % " nil") (range 20)))
        written-children parser/written-child-locs
        body-visits (atom 0)]
    (with-redefs [parser/written-child-locs
                  (fn [loc]
                    (when (= body (z/string loc)) (swap! body-visits inc))
                    (written-children loc))]
      (is (= 20 (count (bang-bindings (str "(let [" bindings "] " body ")"))))
          "all twenty binding sites still report")
      (is (= 1 @body-visits)
          "literal body is scanned once for the whole binding form")
      (doseq [bindings ["x nil" "!x (react/createRef)"]]
        (reset! body-visits 0)
        (bang-bindings (str "(let [" bindings "] " body ")"))
        (is (zero? @body-visits)
            "plain bindings and known ref initializers need no ref scan")))))

(deftest bang-prefixed-case-and-metadata-ref-data
  (doseq [code ["(let [!root nil] (case x [:div {:ref !root}] :match nil))"
                "(let [!root nil] ^{:data [:div {:ref !root}]} [])"
                "(let [!root nil] ^:marked [:div {:ref '!root}])"]]
    (is (= "Name it `root`." (-> code bang-bindings first :hint))
        "case constants and metadata add no ref uses"))
  (doseq [code ["(let [!root nil] (case x :match [:div {:ref !root}] nil))"
                "(let [!root nil] (case x :match nil [:div {:ref !root}]))"
                "(let [!root nil] ^{:data nil} [:div {:ref !root}])"
                "(let [!root nil] ^:marked [:div {:ref !root}])"]]
    (is (= "Name it `root-ref`: it holds a ref." (-> code bang-bindings first :hint))
        "evaluated case branches and metadata targets retain ref uses")))

(deftest bang-prefixed-qualified-ref-symbol
  (doseq [use ["app/!root" "cljs.core/!root" ":!root" "\"!root\""]]
    (is (= "Name it `root`."
           (-> (str "(let [!root nil] [:div {:ref " use "}])") bang-bindings first :hint))
        "qualified symbols and non-symbol values never name a local use")))

(deftest bang-prefixed-auto-resolved-key-spelling
  (doseq [[binding key]
          [["{::keys [!source]}" "::!source"]
           ["{::alias/keys [!source]}" "::alias/!source"]
           ["#::{:keys [!source]}" "::!source"]
           ["#::alias{:keys [!source]}" "::alias/!source"]
           ["#::alias{:foo/keys [!source]}" ":foo/!source"]
           ["#::alias{:keys ^:marked [!source]}" "::alias/!source"]]]
    (is (= (str "Name it `source`. It also renames the key `" key "`; rename it where the map is built.")
           (-> (str "(ns app.views) (fn [" binding "] !source)") bang-bindings first :hint))
        "auto-resolved keys keep source spelling without resolving namespaces")))

(deftest bang-prefixed-strs-stringifies-entry
  (doseq [[binding key]
          [["{:strs [foo/!source]}" "foo/!source"]
           ["{:strs [!source]}" "!source"]
           ["{:foo/strs [!source]}" "!source"]
           ["#:foo{:strs [!source]}" "!source"]]]
    (is (= (str "Name it `source`. It also renames the key `" (pr-str key)
                "`; rename it where the map is built.")
           (-> (str "(fn [" binding "] !source)") bang-bindings first :hint))
        "string key preserves entry namespace and ignores marker namespace")))

(deftest bang-prefixed-repeated-name-ref-uses
  (doseq [code ["(fn ([!root] [:div {:ref !root}]) ([!root other] !root))"
                "(letfn [(a [!root] [:div {:ref !root}]) (b [!root] !root)] nil)"
                "(let [!root nil !root nil] [:div {:ref !root}])"
                "(let [!root nil] [:div {:ref !root}] (let [!root nil] [:div {:ref !root}]))"
                "(fn [[!root [!root]]] [:div {:ref !root}])"]]
    (is (= ["Name it `root`." "Name it `root`."] (mapv :hint (bang-bindings code)))
        "repeated names cannot acquire ref suffixes from uses"))
  (is (= ["Name it `root-ref`: it holds a ref." "Name it `root`."]
         (mapv :hint (bang-bindings "(let [!root (react/createRef) !root nil] [:div {:ref !root}])")))
      "ref initializer retains its own suffix despite repeated names")
  (is (= ["`root` is already bound; pick another name." "`root` is already bound; pick another name."]
         (mapv :hint (bang-bindings "(fn ([root !root] [:div {:ref !root}]) ([!root other third] !root))")))
      "repeated names keep plain-name clashes"))

(deftest bang-prefixed-merge-rejects-platform-suffix-clash
  (doseq [code ["(let [#?@(:clj [root-ref nil] :cljs []) !root #?(:clj (react/createRef) :cljs nil)] !root)"
                "(let [#?@(:clj [] :cljs [root-ref nil]) !root #?(:clj nil :cljs (react/createRef))] !root)"]]
    (is (str/ends-with? (-> code bang-bindings first :hint) "pick another name.")
        "suffix rejected in either reader view cannot remain a suggestion"))
  (is (= ["`open` is already bound; pick another name."]
         (mapv :hint (bang-bindings "(let [open false !open #?(:clj (atom false) :cljs (atom true))] @!open)")))
      "identical view hints keep the clash hint"))

(deftest conditional-core-refer-keeps-local-map-on-both-platforms
  (let [source "(ns app.core (:require #?(:clj [clojure.core :refer [map]])))
                (defn labels [xs]
                  (let [map (fn [f coll] (mapv f coll))]
                    (vec (map str xs))))"
        file-ns-info (parser/find-ns-info (z/of-string source))]
    (is (empty? (:vec-of-map-filter (parse idioms/group file-ns-info "labels.cljc" [source])))
        "local map wins on both platforms despite conditional core refer")))

(deftest conditional-as-thread-name-shadows-core-map
  (is (empty? (:vec-of-map-filter
               (parse ["(defn run [transform ready? f xs]"
                       "  (cond-> transform ready? (as-> map (vec (map f xs)))))"])))
      "as-thread step uses locally bound map"))

(deftest conditional-method-parameter-shadows-core-not
  (let [source "(ns app)
                (defprotocol P (run [this not]))
                (reify P
                  #?(:clj (run [this not] (not (= 1 2)))
                     :cljs (run [this not] (not (= 1 2)))))"]
    (is (empty? (:negated-equality
                 (parse idioms/group (parser/find-ns-info (z/of-string source)) "methods.cljc" [source])))
        "method parameters on both platforms hide core negation")))

(deftest bang-prefixed-body-local-for-is-an-evaluated-call
  (is (= "`step` is already bound; pick another name."
         (:hint (first (bang-bindings "(let [!step :outer] (let [step :inner for (fn [_ x] x)] (for [!step nil] !step)))"))))
      "symbol anywhere in the form blocks the candidate"))

(deftest bang-prefixed-body-dynamic-binding-retains-lexical-use
  (is (= "`step` is already bound; pick another name."
         (:hint (second (bang-bindings
                         "(def ^:dynamic !step nil) (let [!step :outer] (let [step :inner] (binding [!step :bound] !step)))"))))
      "symbol anywhere in the form blocks the candidate"))

(deftest bang-prefixed-body-with-redefs-retains-lexical-use
  (is (= "`step` is already bound; pick another name."
         (:hint (second (bang-bindings
                         "(def !step nil) (let [!step :outer] (let [step :inner] (with-redefs [!step :bound] !step)))"))))
      "symbol anywhere in the form blocks the candidate"))

(deftest bang-prefixed-body-other-binding-forms-only-possibly-shadow
  (doseq [head ["for" "doseq" "dotimes" "when-let" "if-let" "when-some" "if-some" "with-open"
                "lib/let" "lib/defn"]]
    (is (= "`step` is already bound; pick another name."
           (-> (str "(let [!step :outer] (let [step :inner] (" head " [!step nil] !step)))")
               bang-bindings first :hint))
        "symbol anywhere in the form blocks the candidate")))

(deftest bang-prefixed-body-local-let-does-not-hide-arguments
  (is (= "`step` is already bound; pick another name."
         (:hint (first (bang-bindings "(let [!step :outer] (let [step :inner let (fn [_ x] x)] (let [!step nil] !step)))"))))
      "symbol anywhere in the form blocks the candidate"))

(deftest bang-prefixed-body-syntax-quote-unquote-retains-use
  (is (= "`step` is already bound; pick another name."
         (:hint (first (bang-bindings "(let [!step :outer] (let [step :inner] `(~!step)))"))))
      "symbol anywhere in the form blocks the candidate"))

(deftest bang-prefixed-body-syntax-quote-counts-all-occurrences
  (is (= "`step` is already bound; pick another name."
         (:hint (first (bang-bindings "(let [!step :outer] (let [step :inner] `(let [!step nil] !step)))"))))
      "symbol anywhere in the form blocks the candidate"))

(deftest bang-prefixed-body-syntax-quote-nested-data-retains-use
  (is (= "`step` is already bound; pick another name."
         (:hint (first (bang-bindings "(let [!step :outer] (let [step :inner] `('!step)))"))))
      "symbol anywhere in the form blocks the candidate"))

(deftest bang-prefixed-body-plain-quote-around-syntax-quote-stays-data
  (is (= "`step` is already bound; pick another name."
         (:hint (first (bang-bindings "(let [!step :outer] (let [step :inner] '`(~!step)))"))))
      "symbol anywhere in the form blocks the candidate"))

(deftest bang-prefixed-body-syntax-quote-spliced-unquote-retains-use
  (is (= "`step` is already bound; pick another name."
         (:hint (first (bang-bindings "(let [!step :outer] (let [step :inner] `(~@!step)))"))))
      "symbol anywhere in the form blocks the candidate"))

(deftest bang-prefixed-body-foreign-fn-head-retains-arguments
  (let [source "(ns app (:require [lib :refer [fn]])) (let [!step :outer] (let [step :inner] (fn [!step] !step)))"]
    (is (= "`step` is already bound; pick another name."
           (-> (parse idioms/group (parser/find-ns-info (z/of-string source)) [source])
               :bang-prefixed-binding first :hint))
        "symbol anywhere in the form blocks the candidate")))

(deftest bang-prefixed-body-local-for-vector-retains-use
  (is (= "`step` is already bound; pick another name."
         (:hint (first (bang-bindings "(let [!step :outer] (let [step :inner for (fn [x] x)] (for [!step nil])))"))))
      "symbol anywhere in the form blocks the candidate"))

(deftest bang-prefixed-body-nested-syntax-quote-retains-use
  (is (= "`step` is already bound; pick another name."
         (:hint (first (bang-bindings "(let [!step :outer] (let [step :inner] `('`(~!step))))"))))
      "symbol anywhere in the form blocks the candidate"))

(deftest bang-prefixed-form-symbols-include-quoted-data
  (doseq [body ["'step" "(quote step)" "`step" "`(~step)" "'`step" "#_step nil"]]
    (is (= "`step` is already bound; pick another name."
           (-> (str "(let [!step nil] " body ")") bang-bindings first :hint))
        "quoted or discarded symbol blocks the plain name")))

(deftest bang-prefixed-form-symbols-include-comment-body
  (is (= "`step` is already bound; pick another name."
         (:hint (first (bang-bindings "(let [!step nil] (comment step))"))))
      "symbol in comment form blocks the plain name"))

(deftest bang-prefixed-form-symbols-include-case-constant
  (is (= "`step` is already bound; pick another name."
         (:hint (first (bang-bindings "(let [!step nil] (case value step true false))"))))
      "symbol used only as case constant blocks the plain name"))

(deftest bang-prefixed-form-symbols-include-qualified-names
  (is (= "`step` is already bound; pick another name."
         (:hint (first (bang-bindings "(let [!step nil] app/step)"))))
      "qualified symbol blocks its name part"))

(deftest bang-prefixed-form-symbols-ignore-nonsymbols
  (is (= "Name it `step`."
         (:hint (first (bang-bindings "(let [!step nil] [:step \"step\" \\s 42])"))))
      "keywords strings characters and numbers do not block names"))

(deftest bang-prefixed-form-symbols-stay-inside-owning-form
  (is (= "Name it `step`."
         (:hint (first (bang-bindings "(do step (let [!step nil] !step) step)"))))
      "symbols outside the binding form do not block names"))

(deftest bang-prefixed-form-symbols-include-initializer
  (is (= "`step` is already bound; pick another name."
         (:hint (first (bang-bindings "(let [!step step] !step)"))))
      "symbol in initializer blocks the plain name"))

(deftest bang-prefixed-form-symbols-include-all-reader-branches
  (is (= "`step` is already bound; pick another name."
         (:hint (first (bang-bindings "(let [!step #?(:clj step :cljs nil)] !step)"))))
      "whole written form includes every reader branch"))

(deftest bang-prefixed-form-symbols-include-letfn-star
  (is (= "`step` is already bound; pick another name."
         (:hint (first (bang-bindings "(let [!step nil] (letfn* [step (fn [] !step)] step))"))))
      "letfn star declaration blocks the plain name"))

(deftest bang-prefixed-form-symbols-block-ref-suffix
  (doseq [body ["'root-ref" "app/root-ref" "(comment root-ref)"]]
    (is (= "`root-ref` is already bound; pick another name."
           (-> (str "(let [!root (react/createRef)] " body ")") bang-bindings first :hint))
        "symbol occurrence blocks ref suffix")))

(defn- hint-scan-work [code]
  (let [walk tree-seq
        scans (atom 0)
        visits (atom 0)]
    (with-redefs [clojure.core/tree-seq
                  (fn [branch? children root]
                    (if (and (identical? branch? n/inner?) (identical? children n/children))
                      (do (swap! scans inc)
                          (walk (fn [node] (swap! visits inc) (branch? node)) children root))
                      (walk branch? children root)))]
      {:hints (mapv :hint (bang-bindings code))
       :scans @scans
       :visits @visits})))

(deftest bang-prefixed-body-many-uses-linear-work
  (let [uses 200
        {:keys [hints scans visits]} (hint-scan-work (str "(let [!step nil] " (apply str (repeat uses "!step ")) ")"))]
    (is (= ["Name it `step`."] hints)
        "repeated bang uses leave plain name free")
    (is (= 1 scans)
        "finding collects symbol names once")
    (is (<= uses visits (* 3 uses))
        "node visits grow linearly with repeated uses")))

(deftest bang-prefixed-body-many-sequential-bindings-linear-work
  (let [bindings 200
        {:keys [hints scans visits]}
        (hint-scan-work (str "(let [!step nil] (let [" (apply str (repeat bindings "step nil ")) "] !step))"))]
    (is (= ["`step` is already bound; pick another name."] hints)
        "sequential bindings block plain name")
    (is (= 1 scans)
        "finding collects symbol names once")
    (is (<= bindings visits (* 6 bindings))
        "node visits grow linearly with sequential bindings")))

(deftest bang-prefixed-body-many-let-clauses-linear-work
  (let [clauses 200
        {:keys [hints scans visits]}
        (hint-scan-work (str "(for [!step xs " (apply str (repeat clauses ":let [a 0] ")) "] !step)"))]
    (is (= ["Name it `step`."] hints)
        "let clauses without plain name leave hint free")
    (is (= 1 scans)
        "finding collects symbol names once")
    (is (<= clauses visits (* 10 clauses))
        "node visits grow linearly across let clauses")))

(deftest bang-prefixed-body-many-case-constants-linear-work
  (let [constants 200
        {:keys [hints scans visits]}
        (hint-scan-work (str "(let [!step nil] (case value (" (apply str (repeat constants "step ")) ") true false))"))]
    (is (= ["`step` is already bound; pick another name."] hints)
        "case constants block plain name")
    (is (= 1 scans)
        "finding collects symbol names once")
    (is (<= constants visits (* 3 constants))
        "node visits grow linearly with case constants")))

(deftest bang-prefixed-body-scan-runs-once-per-form
  (is (zero? (:scans (hint-scan-work "(let [step nil] (fn [value] [step value]))")))
      "forms without findings need no symbol scan")
  (let [{:keys [hints scans]}
        (hint-scan-work "(let [!step (react/createRef) !root (react/createRef)] [!step !root])")]
    (is (= ["Name it `step-ref`: it holds a ref." "Name it `root-ref`: it holds a ref."] hints)
        "both ref findings retain safe suffixes")
    (is (= 1 scans)
        "form collects symbol names once for both findings")))

(deftest bang-prefixed-body-many-findings-linear-work
  (let [bindings 200
        sites (apply str (map #(str "!root" % " (react/createRef) ") (range bindings)))
        expected-hints (mapv #(str "Name it `root" % "-ref`: it holds a ref.") (range bindings))]
    (doseq [[prefix views] [["" 1] ["#?@(:clj [] :cljs []) " 2]]]
      (let [{:keys [hints scans visits]} (hint-scan-work (str "(let [" prefix sites "] nil)"))]
        (is (= expected-hints hints)
            "all findings retain safe ref suffixes")
        (is (= views scans)
            "symbol names are collected once per reader view")
        (is (<= (* bindings views) visits (* 10 bindings views))
            "node visits grow linearly with findings across reader views")))))

(defn- short-rewrites
  ([lines] (short-rewrites {} lines))
  ([config lines]
   (mapv :rewrite (:short-thread (parse (idioms/make-group config) lines)))))

(deftest higher-order-weight-defaults-to-one
  (doseq [weight [nil 0 -1 "2" 1.5]]
    (is (empty? (rewrites (idioms/make-group {:higher-order-weight weight}) ["(distinct (map :country rows))"]))
        "invalid or absent weight keeps default behavior")))

(deftest higher-order-weight-counts-resolved-core-calls
  (is (= ["(->> rows (map :country) distinct)"]
         (rewrites (idioms/make-group {:higher-order-weight 2})
                   ["(distinct (map :country rows))" "(inc (count rows))"]))
      "higher-order call reaches threshold while ordinary calls do not"))

(deftest higher-order-weight-recognizes-qualified-core
  (is (= ["(->> rows (cljs.core/map :country) distinct)"]
         (rewrites (idioms/make-group {:higher-order-weight 2}) ["(distinct (cljs.core/map :country rows))"]))
      "qualified core function receives configured weight"))

(deftest higher-order-weight-leaves-shadowed-map-alone
  (is (empty? (rewrites (idioms/make-group {:higher-order-weight 2})
                        ["(defn map [x] x)" "(distinct (map rows))"
                         "(let [map identity] (distinct (map rows)))"
                         "(distinct (lib/map rows))"]))
      "project functions and locals receive ordinary weight"))

(deftest higher-order-weight-does-not-special-case-into
  (is (empty? (rewrites (idioms/make-group {:higher-order-weight 2})
                        ["(distinct (into [] (map :id) rows))"]))
      "into with transducer receives ordinary weight"))

(deftest short-thread-nests-thread-first
  (is (= ["(inc (count rows))"] (short-rewrites ["(-> rows count inc)"]))
      "two ordinary calls read nested"))

(deftest short-thread-nests-thread-last
  (doseq [weight [1 2]]
    (is (= ["(map :id xs)"] (short-rewrites {:higher-order-weight weight} ["(->> xs (map :id))"]))
        "single map stays below threshold with either weight")))

(deftest short-thread-shares-weighted-threshold
  (is (= ["(distinct (map :a xs))"] (short-rewrites ["(->> xs (map :a) distinct)"]))
      "two calls stay below default threshold")
  (is (empty? (short-rewrites {:higher-order-weight 2} ["(->> xs (map :a) distinct)"]))
      "weighted map and distinct reach threshold"))

(deftest short-thread-counts-initial-call
  (is (empty? (short-rewrites ["(-> (distinct rows) count inc)"]))
      "initial call contributes to nested chain")
  (is (= ["(inc (count rows))"] (short-rewrites ["(-> (count rows) inc)"]))
      "initial and step total two calls"))

(deftest short-thread-keeps-keyword-step
  (is (= ["(:name user)"] (short-rewrites ["(-> user :name)"]))
      "keyword becomes callable head"))

(deftest short-thread-keeps-explicit-arguments
  (is (= ["(assoc (get state :item) :ready true)" "(reduce + 0 xs)"]
         (short-rewrites ["(-> state (get :item) (assoc :ready true))" "(->> xs (reduce + 0))"]))
      "thread direction preserves argument order"))

(deftest short-thread-respects-configured-minimum
  (is (empty? (short-rewrites {:min-calls 2} ["(-> rows count inc)"]))
      "two calls reach configured threshold"))

(deftest short-thread-hint-and-baseline-identity
  (let [[a b c] (:short-thread (parse ["(defn view [rows] [(-> rows count inc)])"
                                       "(defn view [rows]\n [(-> rows\n count inc)])"
                                       "(defn view [rows] [(-> rows count dec)])"]))
        identity #(baseline/issue->identity :short-thread %)]
    (is (= "Nest it: (inc (count rows))" (:hint a))
        "hint contains complete nested rewrite")
    (is (= "view" (:test a))
        "finding retains top-level definition")
    (is (= (identity a) (identity b))
        "formatting and position leave form identity unchanged")
    (is (not= (identity a) (identity c))
        "different steps retain separate identities")
    (is (= (identity a) (edn/read-string (pr-str (identity a))))
        "identity round-trips through edn")))

(defn- source-result [weight source]
  (parse (idioms/make-group {:higher-order-weight weight})
         (parser/find-ns-info (z/of-string source)) "sample.cljc" [source]))

(defn- replace-finding [source finding]
  (loop [loc (z/of-string source)]
    (cond
      (z/end? loc) (throw (ex-info "finding position absent" finding))
      (= [(:row finding) (:col finding)] (parser/position loc))
      (z/root-string (z/replace loc (z/node (z/of-string (:rewrite finding)))))
      :else (recur (z/next loc)))))

(deftest short-thread-and-nested-call-chain-agree
  (doseq [weight [1 2]
          [nested thread] [["(inc (count rows))" "(-> rows count inc)"]
                           ["(map :id xs)" "(->> xs (map :id))"]
                           ["(distinct (map :a xs))" "(->> xs (map :a) distinct)"]
                           ["(inc (count (distinct rows)))" "(-> (distinct rows) count inc)"]
                           ["(:name user)" "(-> user :name)"]
                           ["(set (filter f (map g xs)))" "(->> xs (map g) (filter f) set)"]
                           ["(nil? (count rows))" "(-> rows count nil?)"]
                           ["(run! f rows)" "(->> rows (run! f))"]
                           ["(reduce-kv f 0 rows)" "(->> rows (reduce-kv f 0))"]
                           ["(inc (count []))" "(-> [] count inc)"]
                           ["(get (first (sort rows)) :id)" "(-> rows sort first (get :id))"]
                           ["(count ())" "(-> () count)"]
                           ["(get m (vec (sort (distinct xs))))" "(->> xs distinct sort vec (get m))"]
                           ["(ns sample (:require [clojure.core :refer [->]])) (let [-> (fn [x f] x)] (count []))"
                            "(ns sample (:require [clojure.core :refer [->]])) (let [-> (fn [x f] x)] (-> [] count))"]
                           ["(cond-> [] #?@(:clj [false vec]) true (inc count))"
                            "(cond-> [] #?@(:clj [false vec]) true (-> count inc))"]
                           ["(ns sample (:require [clojure.core :refer [->] :rename {-> pipe}])) (pipe [] (inc count))"
                            "(ns sample (:require [clojure.core :refer [->] :rename {-> pipe}])) (pipe [] (-> count inc))"]
                           ["#:demo{:id 1}" "#:demo{(-> :id) 1}"]
                           ["(def s \"abc\")" "(def s ^String (-> \"abc\"))"]
                           [(str "(ns sample (:require #?(:clj [clojure.string :as s] :cljs [other :as s]))) "
                                 "#?(:clj (s/capitalize (s/lower-case (s/trim x))))")
                            (str "(ns sample (:require #?(:clj [clojure.string :as s] :cljs [other :as s]))) "
                                 "#?(:clj (-> x s/trim s/lower-case s/capitalize))")]
                           [(str "(ns sample (:require [clojure.core :refer [map] :rename {map xf}])) "
                                 "(let [xf (fn [_ xs] xs)] (distinct (xf inc rows)))")
                            (str "(ns sample (:require [clojure.core :refer [map] :rename {map xf}])) "
                                 "(let [xf (fn [_ xs] xs)] (->> rows (xf inc) distinct))")]
                           ["(ns sample (:refer-clojure :exclude [map])) (do (defn map [_ xs] xs)) (distinct (map inc [1 2]))"
                            (str "(ns sample (:refer-clojure :exclude [map])) "
                                 "(do (defn map [_ xs] xs)) (->> [1 2] (map inc) distinct)")]
                           ["(get rows #^String k)" "(-> rows (get #^String k))"]
                           ["(get rows ^String k)" "(-> rows (get ^String k))"]]]
    (let [nested-findings (:nested-call-chain (source-result weight nested))
          thread-findings (:short-thread (source-result weight thread))]
      (is (not (and (seq nested-findings) (seq thread-findings)))
          "nested chain and equivalent thread never both produce findings")
      (doseq [finding thread-findings]
        (is (empty? (:nested-call-chain (source-result weight (replace-finding thread finding))))
            "reported thread rewrites below nested threshold"))
      (doseq [finding nested-findings]
        (is (empty? (:short-thread (source-result weight (replace-finding nested finding))))
            "reported nested chain rewrites above short-thread threshold")))))

(deftest short-thread-leaves-other-thread-macros-alone
  (is (empty? (short-rewrites ["(as-> rows x (count x))"
                               "(cond-> rows ready count)"
                               "(cond->> rows ready (map :id))"
                               "(some-> rows count)"
                               "(some->> rows (map :id))"
                               "(doto rows count)"]))
      "uncertain thread retains written form"))

(deftest short-thread-leaves-non-core-thread-head-alone
  (is (empty? (short-rewrites ["(lib/-> rows count)"
                               "(let [-> identity] (-> rows count))"
                               "(defmacro -> [x] x) (-> rows count)"]))
      "uncertain thread retains written form"))

(deftest short-thread-leaves-interop-steps-alone
  (is (empty? (short-rewrites ["(-> value .trim)"
                               "(-> value (.substring 1))"
                               "(-> value String/valueOf)"
                               "(-> value (String/valueOf))"
                               "(-> value js/parseInt)"]))
      "uncertain thread retains written form"))

(deftest short-thread-leaves-macro-steps-alone
  (is (empty? (short-rewrites ["(-> value delay)"
                               "(-> value (when ready))"
                               "(defmacro wrap [x] x) (-> value wrap)"]))
      "uncertain thread retains written form"))

(deftest short-thread-leaves-special-form-steps-alone
  (is (empty? (short-rewrites ["(-> value (if ready other))"
                               "(-> value (do))"
                               "(-> value (let [x 1] x))"]))
      "uncertain thread retains written form"))

(deftest short-thread-leaves-macro-initial-value-alone
  (is (empty? (short-rewrites ["(-> (when ready rows) count)"
                               "(-> (delay rows) count)"
                               "(defmacro seed [] nil) (-> (seed) count)"]))
      "uncertain thread retains written form"))

(deftest short-thread-leaves-special-form-initial-value-alone
  (is (empty? (short-rewrites ["(-> (if ready rows other) count)"
                               "(-> (do rows) count)"
                               "(-> (let [x rows] x) count)"]))
      "uncertain thread retains written form"))

(deftest short-thread-leaves-nested-thread-steps-alone
  (is (empty? (short-rewrites ["(-> rows (-> count))"
                               "(->> rows (->> count))"
                               "(-> rows (as-> x (count x)))"
                               "(-> rows (cond-> ready count))"]))
      "uncertain thread retains written form"))

(deftest short-thread-leaves-reader-conditionals-alone
  (is (empty? (short-rewrites ["(-> rows #?(:clj count :cljs inc))"
                               "(-> rows #?@(:clj [count] :cljs [inc]))"]))
      "uncertain thread retains written form"))

(deftest short-thread-leaves-discard-alone
  (is (empty? (short-rewrites ["(-> rows #_distinct count)"]))
      "uncertain thread retains written form"))

(deftest short-thread-leaves-comments-alone
  (is (empty? (short-rewrites ["(-> rows ; retain context\n count)"
                               "(-> rows (get ; retain context\n :id))"]))
      "uncertain thread retains written form"))

(deftest short-thread-leaves-quoted-forms-alone
  (is (empty? (short-rewrites ["'(-> rows count)"
                               "`(-> rows count)"
                               "(quote (-> rows count))"]))
      "uncertain thread retains written form"))

(deftest short-thread-leaves-comment-forms-alone
  (is (empty? (short-rewrites ["(comment (-> rows count))"
                               "#_(-> rows count)"]))
      "uncertain thread retains written form"))

(deftest short-thread-leaves-unknown-call-heads-alone
  (is (empty? (short-rewrites ["(-> rows helper)"
                               "(-> rows (lib/prepare))"
                               "(-> (lib/prepare rows) count)"]))
      "uncertain thread retains written form"))

(deftest short-thread-reader-conditional-namespace-views
  (let [source (str "(ns sample.core (:require #?(:clj [clojure.core :as c] :cljs [cljs.core :as c]))) "
                    "(clojure.core/-> rows count inc)")
        info (parser/find-ns-info (z/of-string source))]
    (is (= ["(inc (count rows))"]
           (mapv :rewrite (:short-thread (parse idioms/group info "sample.cljc" [source]))))
        "literal qualified thread resolves to core")))

(deftest short-thread-rejects-divergent-namespace-views
  (let [source "(ns sample.core (:require #?(:clj [clojure.core :as c] :cljs [sample.other :as c]))) (c/-> rows count inc)"
        info (parser/find-ns-info (z/of-string source))]
    (is (empty? (:short-thread (parse idioms/group info "sample.cljc" [source])))
        "shared thread requires agreeing namespace views")))

(deftest higher-order-weight-reader-conditional-namespace-views
  (let [source "(ns sample.core (:require #?(:clj [clojure.core :as c] :cljs [clojure.core :as c]))) (distinct (c/map :id rows))"
        info (parser/find-ns-info (z/of-string source))]
    (is (= 1 (count (:nested-call-chain (parse (idioms/make-group {:higher-order-weight 2}) info "sample.cljc" [source]))))
        "weighted core aliases agree across platforms")))

(deftest short-thread-preserves-function-literal
  (is (= ["#(count %)"] (short-rewrites ["#(-> % count)"]))
      "function literal retains function wrapper"))

(deftest higher-order-weight-keeps-referred-local-at-one
  (let [source "(ns sample.core (:require [clojure.core :refer [map]])) (let [map (fn [f xs] xs)] (distinct (map :id rows)))"
        info (parser/find-ns-info (z/of-string source))]
    (is (empty? (:nested-call-chain (parse (idioms/make-group {:higher-order-weight 2}) info [source])))
        "local binding hides explicit core refer for weighted count")))

(deftest short-thread-leaves-referred-local-macro-name-alone
  (let [source "(ns sample.core (:require [clojure.core :refer [count]])) (let [count identity] (-> rows count))"
        info (parser/find-ns-info (z/of-string source))]
    (is (empty? (:short-thread (parse idioms/group info [source])))
        "local binding prevents core function classification")))

(deftest short-thread-leaves-unreadable-step-head-alone
  (is (empty? (short-rewrites ["(-> rows ())" "(-> rows ((fn [x] x)))" "(-> rows [0])"]))
      "empty and computed step heads cannot produce safe findings"))

(deftest short-thread-reads-platform-specific-branches
  (let [source (str "(ns sample.core (:require #?(:clj [clojure.core :as c] :cljs [sample.other :as c]))) "
                    "#?(:clj (-> rows count) :cljs (-> rows count))")
        info (parser/find-ns-info (z/of-string source))]
    (is (empty? (:short-thread (parse idioms/group info "sample.cljc" [source])))
        "reader branch context stays written")))

(deftest higher-order-weight-covers-eligible-function-list
  (doseq [[function arguments] [["map" "f"] ["mapv" "f"] ["filter" "f"] ["filterv" "f"]
                                ["remove" "f"] ["keep" "f"] ["keep-indexed" "f"] ["map-indexed" "f"]
                                ["mapcat" "f"] ["reduce" "f 0"] ["reduce-kv" "f 0"] ["run!" "f"] ["some" "f"] ["every?" "f"]
                                ["not-any?" "f"] ["sort-by" "f"] ["group-by" "f"]
                                ["partition-by" "f"] ["take-while" "f"] ["drop-while" "f"]]]
    (is (= 1 (count (rewrites (idioms/make-group {:higher-order-weight 2})
                              [(str "(distinct (" function " " arguments " rows))")])))
        "eligible higher-order function receives configured weight")))

(deftest higher-order-weight-supports-larger-positive-integers
  (is (= ["(->> rows (map :id))"]
         (rewrites (idioms/make-group {:higher-order-weight 3}) ["(map :id rows)"]))
      "single weighted call can reach threshold"))

(deftest higher-order-weight-preserves-default-data-slots
  (is (empty? (rewrites ["(inc (count (run! f rows)))" "(inc (count (reduce-kv f 0 rows)))"]))
      "newly weighted functions keep prior default eligibility")
  (is (= 2 (count (rewrites (idioms/make-group {:higher-order-weight 2})
                            ["(inc (count (run! f rows)))" "(inc (count (reduce-kv f 0 rows)))"])))
      "weighted data calls receive their bonus"))

(deftest short-thread-count-is-independent-of-surrounding-call
  (is (empty? (short-rewrites ["(inc (-> rows count inc))"]))
      "enclosing call keeps rewrite at nested threshold")
  (is (empty? (short-rewrites ["(inc (-> rows distinct count inc))"]))
      "outer call does not shorten long thread"))

(deftest short-thread-without-steps
  (is (empty? (short-rewrites ["(-> rows)" "(->> (count rows))"]))
      "empty pipelines stay written")
  (is (empty? (short-rewrites ["(-> (inc (count (distinct rows))))"]))
      "initial call chain can reach threshold without steps"))

(deftest short-thread-leaves-function-literal-without-steps-alone
  (is (empty? (short-rewrites ["#(-> %)" "#(->> %)"]))
      "bare value cannot replace function literal body as a call"))

(deftest higher-order-weight-does-not-overflow
  (is (= ["(->> rows (map :id) distinct)"]
         (rewrites (idioms/make-group {:higher-order-weight Long/MAX_VALUE}) ["(distinct (map :id rows))"]))
      "large valid weight keeps exact count"))

(deftest higher-order-weight-ranks-competing-runs
  (is (= ["(->> xs (map g) (filter f))"]
         (rewrites (idioms/make-group {:higher-order-weight 2})
                   ["(:name (:user (get (filter f (map g xs)) :id)))"]))
      "weighted run wins over longer ordinary run"))

(deftest short-thread-recognizes-higher-order-core-steps
  (doseq [weight [1 2]
          [function arguments] [["map" "f"] ["mapv" "f"] ["filter" "f"] ["filterv" "f"]
                                ["remove" "f"] ["keep" "f"] ["keep-indexed" "f"] ["map-indexed" "f"]
                                ["mapcat" "f"] ["reduce" "f 0"] ["reduce-kv" "f 0"] ["run!" "f"]
                                ["some" "f"] ["every?" "f"] ["not-any?" "f"] ["sort-by" "f"]
                                ["group-by" "f"] ["partition-by" "f"] ["take-while" "f"] ["drop-while" "f"]]
          :when (or (= weight 2) (not (contains? #{"run!" "reduce-kv"} function)))]
    (is (= [(str "(" function " " arguments " rows)")]
           (short-rewrites {:higher-order-weight weight} [(str "(->> rows (" function " " arguments "))")]))
        "known higher-order core step stays below threshold with either weight")))

(deftest short-thread-empty-list-initial-value
  (is (empty? (:short-thread (source-result 1 "(-> () count)")))
      "empty list stays written without throwing"))

(deftest short-thread-referred-arrow-shadowing
  (doseq [source ["(ns sample (:require [clojure.core :refer [->]])) (let [-> (fn [x f] x)] (-> [] count))"
                  "(let [-> identity] nil) (-> [] count)"
                  "(do (defmacro -> [x] x)) (-> [] count)"
                  "(let [#?(:clj -> :cljs other) identity] nil) (-> [] count)"
                  "(ns sample (:require [clojure.core :refer [->] :rename {-> pipe}])) (pipe [] count)"]]
    (is (empty? (:short-thread (source-result 1 source)))
        "written arrow must remain literal and unbound throughout file")))

(deftest short-thread-reader-splice-parent
  (is (empty? (:short-thread (source-result 1 "(cond-> [] #?@(:clj [false vec]) true (-> count inc))")))
      "splice makes enclosing argument slots uncertain"))

(deftest short-thread-renamed-enclosing-thread
  (doseq [source ["(ns sample (:require [clojure.core :refer [->] :rename {-> pipe}])) (pipe [] (-> count inc))"
                  "(delay (-> [] count))" "(unknown (-> [] count))"
                  "(some-> [] (-> count inc))" "(cond-> [] true (-> count inc))"]]
    (is (empty? (:short-thread (source-result 1 source)))
        "macro special form and uncertain parents retain thread")))

(deftest short-thread-reader-context
  (doseq [source ["#:demo{(-> :id) 1}" "(def s ^String (-> \"abc\"))"
                  "#:demo{(-> rows count) 1}" "^String (-> rows str)"
                  "#^String (-> rows str)" "[(-> rows count) #_other]"
                  "[(-> rows count) #?(:clj other)]"]]
    (is (empty? (:short-thread (source-result 1 source)))
        "reader context is preserved by skipping whole family")))

(deftest short-thread-original-reader-branch
  (let [source (str "(ns sample (:require #?(:clj [clojure.string :as s] :cljs [other :as s]))) "
                    "#?(:clj (-> x s/trim s/lower-case s/capitalize))")]
    (is (empty? (:short-thread (source-result 1 source)))
        "reader branch cannot lose its namespace context")))

(deftest short-thread-non-data-argument-slot
  (is (empty? (short-rewrites ["(->> xs distinct sort vec (get m))"]))
      "every step must fill data slot followed by nested chain"))

(deftest higher-order-weight-renamed-local
  (let [prefix "(ns sample (:require [clojure.core :refer [map] :rename {map xf}])) "]
    (doseq [body ["(let [xf (fn [_ xs] xs)] (distinct (xf inc rows)))"
                  "(let [xf identity] nil) (distinct (xf inc rows))"]]
      (is (empty? (:nested-call-chain (source-result 2 (str prefix body))))
          "written renamed head bound anywhere receives weight one"))
    (is (empty? (:nested-call-chain (source-result 2 (str prefix "(distinct (xf inc rows))"))))
        "renamed names receive no bonus")))

(deftest higher-order-weight-nested-definition
  (doseq [definition ["(do (defn map [_ xs] xs))" "(when ready (defn map [_ xs] xs))"
                      "#?(:clj (defn map [_ xs] xs))" "(fn [] (defn map [_ xs] xs))"]]
    (is (empty? (:nested-call-chain
                 (source-result 2 (str "(ns sample (:refer-clojure :exclude [map])) "
                                       definition " (distinct (map inc [1 2]))"))))
        "nested definition prevents uncertain core bonus"))
  (is (empty? (:nested-call-chain
               (source-result 2 "(ns sample (:refer-clojure :exclude [map])) (distinct (map inc rows))")))
      "excluded name without definition receives no fallback bonus"))

(defn- thread-work [source]
  (let [visits (atom 0)
        scopes (atom 0)
        scope-visits (atom 0)
        scans (atom 0)
        renders (atom 0)
        argument-slots (atom 0)
        arguments (var-get #'idioms/call-arguments)
        late-heads (atom 0)
        children n/children
        local? heads/locally-bound?
        cached-scopes (var-get #'heads/cached-form-scopes)
        scan (var-get #'idioms/token-summary)
        render (var-get #'idioms/thread-nesting)
        describe (var-get #'idioms/describe-head)
        result (with-redefs-fn
                 {#'idioms/call-arguments (fn [& args]
                                            (let [result (apply arguments args)]
                                              (swap! argument-slots + (count result))
                                              result))
                  #'heads/cached-form-scopes (fn [& args]
                                               (map (fn [scope] (swap! scope-visits inc) scope)
                                                    (apply cached-scopes args)))
                  #'n/children (fn [node] (swap! visits inc) (children node))
                  #'heads/locally-bound? (fn [& args] (swap! scopes inc) (apply local? args))
                  #'idioms/token-summary (fn [& args] (swap! scans inc) (apply scan args))
                  #'idioms/thread-nesting (fn [& args] (swap! renders inc) (apply render args))
                  #'idioms/describe-head (fn [& args]
                                           (when-not parser/*file-memo* (swap! late-heads inc))
                                           (apply describe args))}
                 #(source-result 1 source))]
    {:result result
     :visits @visits
     :scopes @scopes
     :scope-visits @scope-visits
     :scans @scans
     :renders @renders
     :argument-slots @argument-slots
     :late-heads @late-heads}))

(deftest short-thread-long-flat-thread-linear-work
  (let [steps 200
        {:keys [result visits renders]} (thread-work (str "(-> x " (str/join " " (repeat steps "inc")) ")"))]
    (is (empty? (:short-thread result))
        "long thread stays written")
    (is (zero? renders)
        "rejected thread never renders nested prefixes")
    (is (<= visits (* 100 steps))
        "node visits grow linearly with written steps")))

(deftest higher-order-weight-default-siblings-linear-work
  (let [calls 200
        bindings (->> calls range (map #(str "x" % " 0")) (str/join " "))
        siblings (->> calls range (map #(str "(inc x" % ")")) (str/join " "))
        {:keys [result visits scopes scope-visits scans]} (thread-work (str "(let [" bindings "] " siblings ")"))]
    (is (empty? (:nested-call-chain result))
        "ordinary sibling calls stay below threshold")
    (is (zero? scans)
        "default weight does not index file bindings for ordinary calls")
    (is (<= scopes (* 2 calls))
        "scope queries grow linearly at default weight")
    (is (<= scope-visits (* 20 calls))
        "scope traversal grows linearly at default weight")
    (is (<= visits (* 100 calls))
        "node visits grow linearly with sibling calls")))

(deftest short-thread-siblings-realize-heads-with-cache
  (let [threads 200
        names (->> threads range (map #(str "x" %)) (str/join " "))
        source (str "(let [{:keys [" names "]} row] [" (str/join " " (repeat threads "(-> xs count)")) "])")
        {:keys [result visits scans renders late-heads]} (thread-work source)]
    (is (= threads (count (:short-thread result)))
        "sibling threads produce findings")
    (is (= 1 scans)
        "token positions are summarized once per view")
    (is (= threads renders)
        "only actual findings render nested forms")
    (is (zero? late-heads)
        "head descriptions are realized while file cache is bound")
    (is (<= visits (* 200 threads))
        "node visits grow linearly with short threads")))

(deftest short-thread-both-metadata-spellings
  (doseq [source ["(-> rows (get #^String k))" "(-> rows (get ^String k))"]]
    (is (empty? (short-rewrites [source]))
        "both metadata reader spellings retain thread")))

(deftest higher-order-weight-file-wide-binding-families
  (doseq [binding ["(letfn* [map (fn [f xs] xs)] nil)"
                   "(fn map [x] x)" "(fn [map] nil)"
                   "(let [#^Object map identity] nil)"
                   "(defrecord Box [map])"
                   "(reify Shape (area [_ map] map))"
                   "(as-> rows map nil)"
                   "(try nil (catch Exception map nil))"
                   "(declare map)"
                   "(def #?(:clj map :cljs other) identity)"
                   "(ns sample (:require [clojure.core :refer [let] :rename {let bind}])) (bind [map identity] nil)"]]
    (is (empty? (:nested-call-chain (source-result 2 (str binding " (distinct (map inc rows))"))))
        "binding anywhere prevents bonus for written head")))

(deftest higher-order-weight-requires-agreeing-core-views
  (let [source (str "(ns sample #?(:clj (:refer-clojure :exclude [map]))) "
                    "(distinct (map inc rows))")]
    (is (empty? (:nested-call-chain (source-result 2 source)))
        "shared call requires certain core resolution on every platform")))

(deftest higher-order-weight-checks-only-possible-bonuses
  (doseq [[weight source] [[1 "(distinct (cljs.core/map inc rows))"]
                           [2 "(inc (count rows))"]]]
    (let [queries (atom 0)
          certain (var-get #'idioms/certain-head)
          result (with-redefs-fn {#'idioms/certain-head (fn [& args]
                                                          (swap! queries inc)
                                                          (apply certain args))}
                   #(source-result weight source))]
      (is (empty? (:nested-call-chain result))
          "calls remain below configured threshold")
      (is (zero? @queries)
          "scope work is limited to heads eligible for extra weight"))))

(deftest token-certainty-quoted-malformed-binding
  (let [result (source-result 1 "(ns demo) '(letfn [x]) (vec (sort (distinct xs))) (-> xs count)")]
    (is (= ["(-> xs distinct sort vec)"] (mapv :rewrite (:nested-call-chain result)))
        "quoted binding data cannot abort default analysis")))

(deftest short-thread-reader-splice-branch
  (is (empty? (:short-thread (source-result 1 "(cond-> [] #?@(:clj [true (-> count inc)]))")))
      "splice branch retains implicit threaded argument"))

(deftest short-thread-macro-vector-data
  (is (empty? (:short-thread (source-result 1 "(defmacro as-data [x] (list 'quote x)) (as-data [(-> xs count)])")))
      "macro argument vector does not establish evaluation"))

(deftest short-thread-arrow-renamed-from-vector
  (is (empty? (:short-thread
               (source-result 1 (str "(ns demo (:refer-clojure :exclude [->]) "
                                     "(:require [clojure.core :refer [vector] :rename {vector ->}])) (-> 1 inc)"))))
      "written arrow cannot resolve to different core var"))

(deftest token-certainty-qualified-binding-targets
  (is (empty? (:short-thread (source-result 1 "(let [{:keys [lib/->]} {:lib/-> vector}] [(-> 1 inc)])")))
      "qualified destructuring token reserves bare arrow name")
  (is (empty? (:nested-call-chain
               (source-result 2 "(with-redefs [clojure.core/map vector] (distinct (clojure.core/map inc rows)))")))
      "qualified var target prevents higher-order bonus"))

(deftest token-certainty-additional-binding-forms
  (doseq [source ["(areduce (int-array [0]) i -> vector (first [(-> 1 inc)]))"
                  "(-> vector (as-> -> vector [(-> 1 inc)]))"
                  "(defmethod choose :value ([->] [(-> 1 inc)]) ([-> x] [(-> x inc)]))"]]
    (is (empty? (:short-thread (source-result 1 source)))
        "non-head arrow token disables short thread regardless of binder shape")))

(deftest token-certainty-reader-selected-binder
  (doseq [source ["(#?(:clj let :cljs loop) [-> vector] [(-> 1 inc)])"
                  (str "(ns demo (:require #?(:clj [clojure.core :refer [let] :rename {let bind}] "
                       ":cljs [other :refer [bind]]))) (bind [-> vector] [(-> 1 inc)])")]]
    (is (empty? (:short-thread (source-result 1 source)))
        "reader-selected binders need no binder analysis")))

(deftest higher-order-weight-namespace-switch
  (doseq [source [(str "(ns a (:require [clojure.core :as c])) (ns b (:require [other :as c])) "
                       "(distinct (c/map inc rows))")
                  "(ns a) (in-ns 'b) (distinct (map inc rows))"]]
    (is (empty? (:nested-call-chain (source-result 2 source)))
        "namespace switches disable bonuses")
    (is (empty? (:short-thread (source-result 1 (str source " (-> rows count)"))))
        "namespace switches disable short thread")))

(deftest higher-order-weight-rebound-output-arrow
  (is (empty? (:nested-call-chain (source-result 2 "(let [->> vector] (distinct (map inc [1 2])))")))
      "rebound output arrow disables weight-driven hint"))

(deftest higher-order-weight-reader-spliced-map-arguments
  (doseq [source ["(distinct (map + #?@(:clj [xs] :cljs [xs ys])))"
                  "(distinct (map + [#?(:clj x :cljs y)]))"]]
    (is (empty? (:nested-call-chain (source-result 2 source)))
        "reader arguments prevent bonus without choosing platform arity")))

(deftest short-thread-nested-vectors-linear-work
  (let [threads 120
        source (str (apply str (repeat threads "[(-> x inc) ")) "nil" (apply str (repeat threads "]")))
        {:keys [result visits scans]} (thread-work source)]
    (is (= threads (count (:short-thread result)))
        "nested vectors retain evaluated threads")
    (is (= 1 scans)
        "overlapping subtrees share token and reader summaries")
    (is (<= visits (* 250 threads))
        "node visits stay linear for overlapping vectors")))

(deftest token-certainty-nested-redefinition-initializers-linear-work
  (let [bindings 120
        source (str "(-> x inc) " (apply str (repeat bindings "(with-redefs [v ")) "nil"
                    (apply str (repeat bindings "] v)")))
        {:keys [result visits scans]} (thread-work source)]
    (is (= 1 (count (:short-thread result)))
        "unrelated redefinitions preserve top-level thread")
    (is (= 1 scans)
        "nested initializers share token summary")
    (is (<= visits (* 250 bindings))
        "node visits stay linear for nested initializers")))

(deftest short-thread-computed-callees-linear-work
  (let [calls 120
        source (str (apply str (repeat calls "(")) "identity" (apply str (repeat calls " identity)")))
        rendered (atom 0)
        raw parser/raw
        {:keys [result visits scans]}
        (with-redefs [parser/raw (fn [loc]
                                   (when-not (= :token (z/tag loc))
                                     (swap! rendered + (count (z/string loc))))
                                   (raw loc))]
          (thread-work source))]
    (is (empty? (:short-thread result))
        "computed callees cannot name arrows")
    (is (zero? @rendered)
        "computed heads are never rendered for name comparison")
    (is (zero? scans)
        "files without eligible heads need no token summary")
    (is (<= visits (* 250 calls))
        "node visits stay linear for computed callees")))

(deftest short-thread-matching-direction-unsupported-arity
  (is (empty? (:short-thread (source-result 1 "(->> ys (map + xs))")))
      "two-collection map cannot follow nested chain data slot"))

(deftest short-thread-evaluated-context-allow-list
  (doseq [source ["(let [n (-> rows count)] n)" "(loop [n (-> rows count)] n)"
                  "(letfn [(size [xs] (-> xs count))] (size rows))"
                  "(if ready (-> rows count) 0)" "(if-not ready 0 (-> rows count))"
                  "(when ready (-> rows count))" "(when-not ready (-> rows count))"
                  "(when-let [xs rows] (-> xs count))" "(if-let [xs rows] (-> xs count) 0)"
                  "(when-some [xs rows] (-> xs count))" "(if-some [xs rows] (-> xs count) 0)"
                  "(do (-> rows count))" "(cond ready (-> rows count))"
                  "(case kind :one (-> rows count) 0)" "(case kind :one 0 (-> rows count))"
                  "(and ready (-> rows count))" "(or ready (-> rows count))"
                  "(fn [xs] (-> xs count))" "(fn size ([xs] (-> xs count)))"
                  "(defn size [xs] (-> xs count))" "(defn- size [xs] (-> xs count))"
                  "(def n (-> rows count))" "(defonce n (-> rows count))"
                  "(doseq [xs rows] (-> xs count))" "(for [xs rows] (-> xs count))"
                  "(clojure.test/testing \"sizes\" (-> rows count))" "(clojure.test/testing \"size\" (-> rows count))"
                  "(try (-> rows count) (catch Exception e 0))"
                  "(try nil (catch Exception e (-> rows count)))"
                  "(try nil (finally (-> rows count)))"
                  "(vector {:size [(-> rows count)]})"]]
    (is (= 1 (count (:short-thread (source-result 1 source))))
        (str "evaluated position permits rewrite: " source))))

(deftest short-thread-uncertain-ancestor-context
  (doseq [source ["(defn wrap [x] x) (wrap [(-> rows count)])"
                  "(unknown {:size [(-> rows count)]})"
                  "(delay [[(-> rows count)]])" "(-> rows (vector [(-> xs count)]))"
                  "(case kind (-> rows count) :one :other)"
                  "#?(:clj [[(-> rows count)]])" "#?@(:clj [[(-> rows count)]])"
                  "`[[(-> rows count)]]" "'[[ (-> rows count)]]"
                  "^Object [[(-> rows count)]]" "#:demo{:size [(-> rows count)]}"]]
    (is (empty? (:short-thread (source-result 1 source)))
        (str "uncertain ancestor retains written data: " source))))

(deftest token-certainty-list-head-binding-still-uses-scope
  (is (empty? (:short-thread (source-result 1 "(letfn [(-> [x f] x)] (-> rows count))")))
      "list-head binding cannot masquerade as core arrow")
  (is (empty? (:nested-call-chain
               (source-result 2 "(letfn [(->> [x f] x)] (distinct (map inc rows)))")))
      "weighted output arrow must remain core in its scope")
  (is (= 1 (count (:nested-call-chain
                   (source-result 2 "(letfn [(map [f xs] xs)] nil) (distinct (map inc rows))"))))
      "unrelated list-head binding needs no file-wide binder index"))

(deftest token-certainty-arrow-data-disables-file
  (doseq [prefix ["'->" "'(-> x inc)" "(ns sample (:refer-clojure :exclude [->>]))"]]
    (is (empty? (:short-thread (source-result 1 (str prefix " (-> rows count)"))))
        "arrow data disables short thread throughout file")
    (is (empty? (:nested-call-chain (source-result 2 (str prefix " (distinct (map inc rows))"))))
        "arrow data disables higher-order bonuses throughout file")))

(deftest higher-order-weight-alias-target-must-only-be-clojure-core
  (doseq [source [(str "(ns sample (:require #?(:clj [clojure.core :as c] :cljs [cljs.core :as c]))) "
                       "(distinct (c/map inc rows))")
                  "(ns sample (:require [cljs.core :as c])) (distinct (c/map inc rows))"
                  (str "(ns sample (:require #?(:clj [clojure.core :as c] :cljs [other :as c]))) "
                       "#?(:clj (distinct (c/map inc rows)))")]]
    (is (empty? (:nested-call-chain (source-result 2 source)))
        "alias with any other target receives weight one")))

(deftest short-thread-shorthand-function-call-context
  (is (empty? (:short-thread (source-result 1 "#(as-data [(-> % count)])")))
      "shorthand function still requires evaluated call arguments")
  (is (= 1 (count (:short-thread (source-result 1 "#(vector [(-> % count)])"))))
      "known shorthand function call evaluates its arguments"))

(deftest short-thread-name-token-outside-call
  (is (empty? (:short-thread (source-result 1 "(let [count identity] nil) (-> rows count)")))
      "non-call name token prevents short step certainty"))

(deftest short-thread-qualified-arrow-after-namespace-change
  (doseq [prefix ["(ns sample) (ns other)" "(ns sample) (in-ns 'other)"]]
    (is (empty? (:short-thread (source-result 1 (str prefix " (clojure.core/-> rows clojure.core/count)"))))
        "qualified arrow cannot bypass file namespace uncertainty")))

(deftest short-thread-head-requires-all-namespace-views
  (is (empty? (:short-thread
               (source-result 1 (str "(ns sample #?(:clj (:require [other :refer :all]))) "
                                     "(clojure.core/-> rows count)"))))
      "bare step must be certain on every active namespace view"))

(deftest higher-order-weight-output-arrow-requires-all-views
  (is (empty? (:nested-call-chain
               (source-result 2 (str "(ns sample #?(:clj (:require [other :refer :all]))) "
                                     "(distinct (clojure.core/map inc rows))"))))
      "weighted output arrow must be certain on every namespace view"))

(deftest higher-order-weight-default-chain-skips-output-certainty
  (let [source (str "(ns sample (:require [other :refer :all])) "
                    "(clojure.core/inc (clojure.core/count (clojure.core/distinct rows)))")]
    (is (= 1 (count (:nested-call-chain (source-result 1 source))))
        "default nested eligibility remains unchanged by weighted output checks")))

(deftest short-thread-function-parameter-context
  (is (empty? (:short-thread
               (source-result 1 "(fn [{:keys [size] :or {size (-> rows count)}}] size)")))
      "parameter declarations stay outside body allow-list"))

(deftest short-thread-function-header-context
  (is (empty? (:short-thread
               (source-result 1 "(defn size {:example (fn [x] (-> x count))} ([xs] xs))")))
      "function header map stays outside body allow-list"))

(deftest short-thread-core-qualified-function-context
  (is (= 1 (count (:short-thread (source-result 1 "(clojure.core/vector [(-> rows count)])"))))
      "qualified core function establishes evaluated context"))

(deftest short-thread-string-library-context
  (is (empty? (:short-thread
               (source-result 1 "(clojure.string/replace text #\"x\" (-> rows str))")))
      "context allow-list requires core namespace"))

(deftest short-thread-binding-pattern-context
  (is (empty? (:short-thread
               (source-result 1 "(let [{:keys [size] :or {size (-> rows count)}} value] size)")))
      "binding patterns stay outside initializer allow-list"))

(deftest short-thread-case-subject-context
  (doseq [source ["(case (-> rows count) 0 :empty :full)" "(case (-> rows count))"]]
    (is (empty? (:short-thread (source-result 1 source)))
        "case permits only result positions")))

(deftest short-thread-qualified-unknown-ancestor
  (is (empty? (:short-thread (source-result 1 "(other/as-data [(-> rows count)])")))
      "qualified unknown head cannot establish evaluation"))

(deftest short-thread-enclosing-call-data-slot
  (is (= 1 (count (:short-thread (source-result 1 "(inc (get (inc (count rows)) (-> key name)))"))))
      "enclosing calls count only through replaced data slot")
  (is (= 1 (count (:short-thread (source-result 1 "(first [:size (-> rows count inc)])"))))
      "vector elements never become enclosing call levels"))

(deftest higher-order-weight-disabled-file-keeps-default-chain
  (let [source "'-> (vec (sort (distinct rows)))"]
    (is (= (:nested-call-chain (source-result 1 source)) (:nested-call-chain (source-result 2 source)))
        "disabled bonuses still count ordinary calls as one")
    (is (= 1 (count (:nested-call-chain (source-result 2 source))))
        "disabled bonuses preserve existing default chain")))

(deftest short-thread-shorthand-enclosing-call
  (doseq [source ["#(inc (-> % count inc))" "(fn [xs] (inc (-> xs count inc)))"]]
    (is (empty? (:short-thread (source-result 1 source)))
        "function body counts enclosing call before offering rewrite"))
  (let [source "#(inc (-> % count))"
        finding (first (:short-thread (source-result 1 source)))]
    (is (= "#(inc (count %))" (replace-finding source finding))
        "replacement retains original shorthand function")
    (is (empty? (:nested-call-chain (source-result 1 (replace-finding source finding))))
        "replacement inside original function remains below threshold")))

(deftest short-thread-bare-weighted-step
  (doseq [weight [1 2 3]
          function ["map" "clojure.core/map" "cljs.core/map" "filter"]]
    (is (empty? (:short-thread (source-result weight (str "(->> rows (map :id) set " function ")"))))
        "bare weighted name prevents rewrite at every weight"))
  (is (= ["(count rows)"] (short-rewrites ["(-> rows count)"]))
      "ordinary bare function remains eligible"))

(deftest short-thread-set-element
  (is (empty? (:short-thread
               (source-result 1 "(let [a (atom 0)] #{(-> [(swap! a inc)] first) (first [(swap! a inc)])})")))
      "set elements retain distinct written forms"))

(deftest short-thread-map-key
  (is (empty? (:short-thread
               (source-result 1 "{(-> rows count) :first (count rows) :second}")))
      "map keys retain distinct written forms")
  (is (= ["(count rows)"] (short-rewrites ["{:size (-> rows count)}"]))
      "map value remains eligible"))

(deftest short-thread-assertion-operand
  (doseq [source ["(clojure.test/is (-> {:ok true} :ok))"
                  "(ns sample (:require [clojure.test :as t])) (t/is (-> {:ok true} :ok))"
                  "(ns sample (:require [clojure.test :refer [is]])) (is (-> {:ok true} :ok))"
                  "(ns sample (:require [clojure.test :refer [is] :rename {is check}])) (check (-> {:ok true} :ok))"]]
    (is (empty? (:short-thread (source-result 1 source)))
        "assertion dispatch retains written operand head")))

(defn- project-result [weight files]
  (with-open [file-system (memory-fs/unix)]
    (doseq [[file source] files]
      (memory-fs/write! (memory-fs/path file-system "/work/src" file) source))
    (let [g (idioms/make-group {:higher-order-weight weight} true)]
      (group/analyze g (parser/analyze-project (memory-fs/typed (memory-fs/path file-system "/work/src")) [g])))))

(deftest short-thread-loaded-enclosing-macro
  (doseq [definition ["(defmacro vector [x] (list 'quote x))" "(defn vector [x] x)" "(def vector identity)"]]
    (is (empty? (:short-thread
                 (project-result 1 {"macros.clj" (str "(ns sample) " definition)
                                    "source.clj" "(ns sample) (load-file \"macros.clj\") (vector [(-> xs count)])"})))
        "project definition prevents core ancestor assumption"))
  (is (= 1 (count (:short-thread
                   (project-result 1 {"source.clj" "(ns sample) (vector [(-> xs count)])"}))))
      "absent project definition permits core ancestor"))

(deftest short-thread-loaded-nested-definitions
  (doseq [wrap ["(do %s)" "(when ready %s)" "(let [] %s)" "#?(:clj %s)" "(do (when ready [%s]))"]
          [definition source] [["(defmacro first [x] (list 'quote x))" "(first #(-> % count inc))"]
                               ["(def -> identity)" "(clojure.core/-> xs count)"]]]
    (is (empty? (:short-thread
                 (project-result 1 {"defs.clj" (str "(ns sample) " (format wrap definition))
                                    "source.clj" (str "(ns sample) (load-file \"defs.clj\") " source)})))
        "nested project definition prevents core assumption")))

(deftest short-thread-loaded-arrow
  (is (empty? (:short-thread
               (project-result 1 {"defs.clj" "(ns sample) (def -> identity)"
                                  "source.clj" "(ns sample) (clojure.core/-> xs count)"})))
      "project arrow definition prevents qualified input hint"))

(deftest short-thread-project-definition-boundaries
  (doseq [defs ["(ns sample) (defmethod -> :tag [x] x)"
                "(ns elsewhere) (def -> identity)"
                "(ns sample) '(def -> identity)"]]
    (is (= 1 (count (:short-thread
                     (project-result 1 {"defs.clj" defs
                                        "source.clj" "(ns sample) (clojure.core/-> xs count)"}))))
        "nondefinitions and other namespaces preserve qualified thread hint"))
  (is (= 1 (count (:nested-call-chain
                   (project-result 1 {"defs.clj" "(ns sample) (do (defmacro first [x] (list 'quote x)))"
                                      "source.clj" "(ns sample) (first (vec (sort xs)))"}))))
      "nested definition leaves default chain index unchanged"))

(deftest higher-order-weight-loaded-arrow
  (is (empty? (:nested-call-chain
               (project-result 2 {"defs.clj" "(ns sample) (defn ->> [& args] :changed)"
                                  "source.clj" "(ns sample) (load-file \"defs.clj\") (distinct (map inc rows))"})))
      "project arrow definition prevents weighted hint"))

(deftest higher-order-weight-loaded-function
  (is (empty? (:nested-call-chain
               (project-result 2 {"defs.clj" "(ns sample) (def map identity)"
                                  "source.clj" "(ns sample) (load-file \"defs.clj\") (distinct (clojure.core/map inc rows))"})))
      "project definition conservatively prevents core bonus"))

(deftest short-thread-bindings-and-bare-steps-linear-work
  (let [size 120
        bindings (->> size range (map #(str "x" % " 0")) (str/join " "))]
    (doseq [[body findings] [[(str "(-> 0 " (str/join " " (repeat size "inc")) ")") 0]
                             [(str "[" (str/join " " (repeat size "(-> x0 inc)")) "]") size]]]
      (let [{:keys [result scope-visits visits]} (thread-work (str "(let [" bindings "] " body ")"))]
        (is (= findings (count (:short-thread result)))
            "thread length determines eligible findings")
        (is (<= scope-visits (* 10 size))
            "binding membership is read once per enclosing form")
        (is (<= visits (* 150 size))
            "node visits stay linear with bindings and bare steps")))))

(deftest short-thread-shorthand-siblings-linear-work
  (doseq [form ["#(-> % inc)" "(fn [x] (-> x inc))" "(-> x inc)"]]
    (let [size 120
          {:keys [result visits argument-slots]} (thread-work (str "(vector " (str/join " " (repeat size form)) ")"))]
      (is (= size (count (:short-thread result)))
          "independent siblings each receive hint")
      (is (<= argument-slots (* 20 size))
          "function boundary and shared parent cache keep argument reads linear")
      (is (<= visits (* 150 size))
          "node visits stay linear for wide parent"))))
