(ns cljs-patrol.heads-test
  (:require
   [cljs-patrol.heads :as heads]
   [clojure.test :refer [deftest is]]
   [rewrite-clj.zip :as z]))

(def ^:private ns-info {:aliases {"r" "reagent.core"}
                        :refers {"defn" "schema.core"}
                        :shadowed-core #{"defn" "fn"}})

(defn- resolve-in
  "Resolve the head of the list `path` steps into `source` reaches."
  [file-ns-info source path]
  (heads/resolve-head (reduce #(%2 %1) (z/of-string source) path) file-ns-info))

(defn- resolve-top [source] (resolve-in ns-info source []))

(deftest heads-resolve-through-ns-form
  (is (= 'cljs.core/when (resolve-top "(when x y)"))
      "reads bare unshadowed name as core")
  (is (= 'cljs.core/when (resolve-top "(clojure.core/when x y)"))
      "reads clojure.core as cljs.core")
  (is (= 'cljs.core/when (resolve-top "(cljs.core/when x y)"))
      "keeps cljs.core")
  (is (= 'reagent.core/with-let (resolve-top "(r/with-let [a 1] a)"))
      "resolves alias")
  (is (= 'schema.core/defn (resolve-top "(defn f :- [s/Str] [x] x)"))
      "resolves refer over core")
  (is (= 'fn (resolve-top "(fn :- [s/Int] [x] x)"))
      "keeps name ns form excludes as written")
  (is (= 'x/when (resolve-top "(x/when a b)"))
      "keeps unknown alias as written")
  (is (= '.foo (resolve-top "(.foo x)"))
      "keeps method call as written")
  (is (= 'Foo. (resolve-top "(Foo. x)"))
      "keeps constructor call as written")
  (is (= 'cljs.core/.. (resolve-top "(.. x foo bar)"))
      "reads .. as core")
  (is (nil? (resolve-top "(:k m)"))
      "gives nil for keyword head")
  (is (nil? (resolve-top "()"))
      "gives nil for empty list"))

(deftest special-forms-resolve-to-core-whatever-shadows-them
  (is (= 'cljs.core/do (resolve-in {:shadowed-core :all} "(do x y)" []))
      "reads special form when ns form may shadow any name")
  (is (= 'when (resolve-in {:shadowed-core :all} "(when x y)" []))
      "keeps other name when ns form may shadow any")
  (is (= 'x/do (resolve-in {} "(x/do a b)" []))
      "keeps special form name under alias as written")
  (is (= 'cljs.core/if (resolve-in {} "(let [if f] (if x y))" [z/down z/right z/right]))
      "reads special form under local of its name"))

(deftest locals-shadow-core-heads
  (is (= 'when (resolve-in {} "(let [when f] (when x y))" [z/down z/right z/right]))
      "keeps head a let binds as written")
  (is (= 'when (resolve-in {} "(fn [when] (when x y))" [z/down z/right z/right]))
      "keeps head a parameter binds as written")
  (is (= 'cljs.core/when (resolve-in {} "(let [other f] (when x y))" [z/down z/right z/right]))
      "reads head no local binds as core")
  (is (= 'cljs.core/let (resolve-in {} "(let [let 1] let)" []))
      "reads head its own form binds as core"))

(deftest macro-aliases-resolve-after-require-aliases
  (is (= 'app.events/save (resolve-in {:aliases {"e" "app.events"}
                                       :macro-aliases {"e" "app.macros"}}
                                      "(e/save x)" []))
      "prefers require alias over macro alias of same name")
  (is (= 'reagent.core/with-let (resolve-in {:macro-refers {"with-let" "reagent.core"}
                                             :shadowed-core #{"with-let"}}
                                            "(with-let [a 1] a)" []))
      "resolves macro refer")
  (is (= 'reagent.core/with-let (resolve-in {:macro-aliases {"r" "reagent.core"}}
                                            "(r/with-let [a 1] a)" []))
      "resolves macro alias"))

(defn- resolve-among
  "Resolve the head of the list `path` steps into `source` reaches, keeping it only when it is a candidate."
  ([candidates source path] (resolve-among {} candidates source path))
  ([file-ns-info candidates source path]
   (heads/resolve-head (reduce #(%2 %1) (z/of-string source) path) file-ns-info candidates)))

(deftest candidate-heads-resolve-as-without-candidates
  (is (= 'cljs.core/when (resolve-among #{'cljs.core/when} "(let [other f] (when x y))" [z/down z/right z/right]))
      "reads candidate head no local binds as core")
  (is (nil? (resolve-among #{'cljs.core/when} "(let [when f] (when x y))" [z/down z/right z/right]))
      "gives nil for candidate head local binds")
  (is (= 'cljs.core/into (resolve-among #{'cljs.core/into} "(clojure.core/into a b)" []))
      "reads clojure.core candidate as cljs.core")
  (is (= 'cljs.core/if (resolve-among #{'cljs.core/if} "(let [if f] (if x y))" [z/down z/right z/right]))
      "reads special form under local of its name"))

(deftest library-candidate-heads-resolve-through-ns-form
  (is (= 'reagent.core/with-let
         (resolve-among {:aliases {"r" "reagent.core"}} #{'reagent.core/with-let} "(r/with-let [a 1] a)" []))
      "resolves candidate through alias")
  (is (= 'reagent.core/with-let
         (resolve-among {:refers {"with-let" "reagent.core"}} #{'reagent.core/with-let} "(with-let [a 1] a)" []))
      "resolves candidate through refer")
  (is (= 'reagent.core/with-let
         (resolve-among {:macro-aliases {"r" "reagent.core"}} #{'reagent.core/with-let} "(r/with-let [a 1] a)" []))
      "resolves candidate through macro alias")
  (is (nil? (resolve-among {:refers {"with-let" "reagent.core"}} #{'cljs.core/let} "(with-let [a 1] a)" []))
      "gives nil for referred head outside candidates"))

(deftest non-candidate-heads-resolve-to-nil
  (is (nil? (resolve-among #{'cljs.core/let} "(r/with-let [a 1] a)" []))
      "gives nil for qualified head outside candidates")
  (is (nil? (resolve-among #{'cljs.core/when} "(.foo x)" []))
      "gives nil for interop head")
  (with-redefs [heads/locally-bound? (fn [& _] (throw (ex-info "bindings read" {})))]
    (is (nil? (resolve-among #{'cljs.core/when} "(let [map f] (map x y))" [z/down z/right z/right]))
        "gives nil for bare head outside candidates without reading bindings")))

(defn- token-at
  "Return the loc of the last token in source whose text is target."
  [source target]
  (->> (iterate z/next (z/of-string source))
       (take-while (complement z/end?))
       (filter #(= target (z/string %)))
       last))

(defn- arity-strings [source]
  (map (fn [{:keys [params body]}] [(z/string params) (mapv z/string body)])
       (heads/arities (-> (z/of-string source) z/down z/right))))

(deftest arities-read-parameters-and-body
  (is (= [["[a]" ["[:span a]"]]] (arity-strings "(defn f \"doc\" {:m 1} [a] [:span a])"))
      "single arity after name, docstring and attr map")
  (is (= [["[]" ["[:i]"]] ["[a]" ["[:b a]"]]] (arity-strings "(defn f ([] [:i]) ([a] [:b a]) {:added 1})"))
      "one entry per arity, trailing attr map left out")
  (is (= [["[s]" ["[:span]"]]] (arity-strings "(rum/defc f < (rum/local 0 ::n) [s] [:span])"))
      "call mixin before parameters")
  (is (= [["[a]" ["a"]]] (arity-strings "(defn f ^:static [a] a)"))
      "metadata on parameters"))

(deftest bound-below-stops-at-ancestor
  (let [in-let (token-at "(defn f [icon] (let [icon 1] [:span icon]))" "icon")
        in-body (token-at "(defn f [icon] [:span icon])" "icon")]
    (is (heads/bound-below? in-let (z/up (z/up (z/up in-let))) "icon")
        "let between token and ancestor binds")
    (is (not (heads/bound-below? in-body (z/up (z/up in-body)) "icon"))
        "ancestor's own parameters left out")
    (is (heads/locally-bound? in-body "icon")
        "same token is bound once ancestor counts")))

(deftest defmethod-parameters-skip-discarded-dispatch
  (is (heads/locally-bound? (token-at "(defmethod render #_:old [:a :b] [x] [:span x])" "x") "x")
      "dispatch vector after discarded form is no parameter list"))

(deftest locals-shadow-library-refers-in-both-resolution-arities
  (let [source "(let [with-let f] (with-let [a 1] a))"
        path [z/down z/right z/right]
        info {:refers {"with-let" "reagent.core"}}]
    (is (= 'with-let (resolve-in info source path))
        "the general resolver keeps a local as written")
    (is (nil? (resolve-among info #{'reagent.core/with-let} source path))
        "candidate resolution rejects the shadowed library var")))

(deftest file-defined-vars-shadow-library-refers-in-both-resolution-arities
  (let [info {:refers {"with-let" "reagent.core"}
              :defined-vars #{"with-let"}}]
    (is (= 'with-let (resolve-in info "(with-let [] x)" [])))
    (is (nil? (resolve-among info #{'reagent.core/with-let} "(with-let [] x)" [])))
    (is (= 'reagent.core/with-let (resolve-among info #{'reagent.core/with-let} "(reagent.core/with-let [] x)" []))
        "a qualified var cannot be shadowed by a bare name")))

(deftest wildcard-refers-match-only-library-candidates
  (let [info {:refer-alls [{:ns "reagent.core"
                            :excludes #{"with-let"}}]}]
    (is (= 'reagent.core/atom (resolve-among info #{'reagent.core/atom} "(atom x)" [])))
    (is (nil? (resolve-among info #{'reagent.core/with-let} "(with-let [] x)" []))
        "excluded exports stay unresolved")
    (is (nil? (resolve-among info #{'other/atom} "(atom x)" []))
        "a wildcard does not refer another namespace's exports")
    (is (= 'other/atom (resolve-among info #{'other/atom} "(other/atom x)" []))
        "wildcards do not override qualified heads")
    (is (nil? (resolve-among info #{'reagent.core/atom} "(:atom x)" [])))))

(deftest explicit-refers-win-over-wildcard-candidates
  (is (nil? (resolve-among {:refers {"is" "app.validation"}
                            :refer-alls [{:ns "clojure.test"
                                          :excludes #{}}]}
                           #{'clojure.test/is} "(is x)" []))))

(deftest candidate-resolution-reads-alias-alternatives-only
  (let [info {:aliases {"t" "my.test"}
              :alias-alternatives {"t" #{"clojure.test" "my.test"}}
              :defined-vars #{"is"}}]
    (is (= 'clojure.test/is (resolve-among info #{'clojure.test/is} "(t/is true)" [])))
    (is (= 'my.test/is (resolve-in info "(t/is true)" []))
        "the general resolver still uses the existing alias map")
    (is (= 'my.test/is (resolve-among info #{'my.test/is 'clojure.test/is} "(t/is true)" []))
        "the existing alias takes precedence when both are candidates")
    (is (nil? (resolve-among info #{'other/is} "(t/is true)" [])))
    (is (nil? (resolve-among info #{'clojure.test/is} "(t/deftest check)" [])))
    (is (nil? (resolve-among info #{'clojure.test/is} "(unknown/is true)" [])))
    (is (nil? (resolve-among info #{'clojure.test/is} "(:t/is true)" [])))
    (is (nil? (resolve-among info #{'clojure.test/is} "()" [])))))
