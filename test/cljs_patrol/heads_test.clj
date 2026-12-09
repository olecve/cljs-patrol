(ns cljs-patrol.heads-test
  (:require
   [cljs-patrol.heads :as heads]
   [cljs-patrol.parser :as parser]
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
  (with-redefs [heads/binding-scopes (fn [& _] (throw (ex-info "bindings read" {})))]
    (is (nil? (resolve-among #{'cljs.core/when} "(let [map f] (map x y))" [z/down z/right z/right]))
        "gives nil for bare head outside candidates without reading bindings")))

(defn- token-at
  "Return the loc of the last node in source whose text is target."
  [source target]
  (->> (iterate z/next (z/of-string source))
       (take-while (complement z/end?))
       (filter #(= target (z/string %)))
       last))

(defn- arity-strings [source]
  (map (fn [{:keys [params body]}] [(z/string params) (mapv z/string body)])
       (heads/arities (-> (z/of-string source) z/down z/right))))

(deftest binding-slots-exclude-values-and-var-names
  (doseq [[source bound unbound]
          [["(defn render [] [sentinel])" [] ["render" "sentinel"]]
           ["(def render [sentinel])" [] ["render" "sentinel"]]
           ["(defonce render [sentinel])" [] ["render" "sentinel"]]
           ["(fn render [] [sentinel])" ["render"] ["sentinel"]]
           ["(this-as receiver [sentinel])" ["receiver"] ["sentinel"]]
           ["(as-> source value transform [sentinel])" ["source" "value"] ["transform" "sentinel"]]
           ["(amap values index result [sentinel])" ["index" "result"] ["values" "sentinel"]]
           ["(areduce values index result initial [sentinel])" ["index" "result"] ["values" "initial" "sentinel"]]]
          :let [loc (token-at source "sentinel")]]
    (doseq [bound-name bound]
      (is (heads/locally-bound? loc bound-name)
          "binding slots introduce locals"))
    (doseq [unbound-name unbound]
      (is (not (heads/locally-bound? loc unbound-name))
          "var names, initializers and bodies introduce no locals"))))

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

(deftest keyed-binding-metadata-shadows-vars
  (doseq [entry [":keys" ":syms" ":strs" ":app/keys"]
          binding ["^String when" "^:outer ^:inner when" "^:marked app/when"]]
    (is (heads/locally-bound? (token-at (str "(let [{" entry " [" binding "]} m] (when ready))") "ready") "when")
        "metadata wrapped keyed name binds its unqualified local name"))
  (is (= 'when (resolve-in {} "(let [{:keys [^String when]} m] (when ready))" [z/down z/right z/right]))
      "metadata wrapped local hides core head")
  (is (nil? (resolve-among #{'cljs.core/when} "(let [{:keys [^String when]} m] (when ready))" [z/down z/right z/right]))
      "candidate resolution honors metadata wrapped local")
  (is (= #{"value"} (heads/binding-names (z/node (z/of-string "{:keys [^:outer ^:inner value]}")) heads/code-forms))
      "custom child reader preserves keyed name metadata handling"))

(deftest keyed-binding-entries-retain-map-pairing
  (is (= #{"a" "b" "c"}
         (heads/binding-names (z/node (z/of-string "{:keys [^String a] :syms [^String b] :strs [^String c]}"))))
      "each keyed entry contributes names from its own value"))

(deftest explicit-map-lookup-vector-binds-no-names
  (is (= #{"local"} (heads/binding-names (z/node (z/of-string "{local [lookup]}"))))
      "lookup vector is data beside explicit binding name"))

(defn- scopes-at [source name]
  (heads/binding-scopes (token-at source "target") name))

(defn- platforms-at [source name]
  (into #{} (mapcat :platforms) (scopes-at source name)))

(defn- resolve-written
  ([source] (resolve-written source nil))
  ([source candidates]
   (let [root (z/of-string source)
         loc (z/up (token-at source "target"))]
     (if candidates
       (heads/resolve-head loc (parser/find-ns-info root) candidates)
       (heads/resolve-head loc (parser/find-ns-info root))))))

(deftest sequential-bindings-apply-in-later-initializers
  (doseq [head ["let" "let*" "loop" "loop*" "binding" "when-let" "if-let" "when-some" "if-some"
                "with-open" "doseq" "for" "dotimes"]]
    (is (= #{:clj :cljs} (platforms-at (str "(" head " [map f next (map target)] next)") "map"))
        "earlier binding reaches later initializer")))

(deftest sequential-bindings-apply-in-body
  (doseq [head ["let" "loop" "binding" "when-let" "if-let" "when-some" "if-some"
                "with-open" "doseq" "for" "dotimes"]]
    (is (= #{:clj :cljs} (platforms-at (str "(" head " [map f] (map target))") "map"))
        "binding reaches body")))

(deftest sequential-binding-excludes-own-initializer
  (is (empty? (scopes-at "(let [map (map target)] map)" "map"))
      "binding starts after its initializer"))

(deftest sequential-binding-excludes-earlier-initializer
  (is (empty? (scopes-at "(let [value (map target) map f] value)" "map"))
      "later binding cannot reach earlier initializer"))

(deftest sequential-binding-conservatively-covers-binding-pattern
  (is (= #{:clj :cljs} (platforms-at "(let [{:keys [map] :or {map target}} value] map)" "map"))
      "destructuring defaults retain possible earlier locals"))

(deftest nested-shadowing-preserves-outer-binding-in-initializer
  (is (= 1 (count (scopes-at "(let [map f] (let [map (map target)] map))" "map")))
      "outer binding remains active in inner initializer"))

(deftest destructuring-introduces-every-local
  (doseq [name ["keyed" "symbolic" "text" "whole" "first-item" "remaining" "nested" "qualified"]]
    (is (= #{:clj :cljs}
           (platforms-at
            "(let [{:keys [keyed app/qualified] :syms [symbolic] :strs [text] :as whole
                    [first-item & remaining] :items {nested :value} :child} data] target)" name))
        "nested destructuring contributes each introduced name")))

(deftest destructuring-excludes-lookups-and-default-values
  (doseq [name ["lookup" "default-value" "&"]]
    (is (empty? (scopes-at "(let [{map lookup :or {map default-value}} data [x & xs] items] target)" name))
        "lookup data and rest marker introduce no locals")))

(deftest comprehension-let-modifier-has-sequential-scope
  (is (= #{:clj :cljs} (platforms-at "(for [x xs :let [map f y (map target)]] y)" "map"))
      "modifier binding reaches its later initializer")
  (is (= #{:clj :cljs} (platforms-at "(doseq [x xs :let [map f] :when (map target)] x)" "map"))
      "modifier binding reaches later qualifier")
  (is (empty? (scopes-at "(for [x xs :let [map (map target)]] map)" "map"))
      "modifier binding excludes own initializer"))

(deftest function-parameters-bind-body
  (doseq [head ["fn" "fn*" "defn render" "defn- render" "defmacro render"]]
    (is (= #{:clj :cljs} (platforms-at (str "(" head " [{:keys [map]} & rest] (map target))") "map"))
        "destructured parameter reaches function body")))

(deftest function-parameter-conservatively-covers-parameter-vector
  (is (= #{:clj :cljs} (platforms-at "(fn [{:keys [map] :or {map target}}] map)" "map"))
      "parameter defaults conservatively retain parameter bindings"))

(deftest function-arities-keep-parameters-separate
  (is (= #{:clj :cljs} (platforms-at "(defn render ([map] (map target)) ([other extra] other))" "map"))
      "parameter reaches its own arity body")
  (is (empty? (scopes-at "(defn render ([map] map) ([other extra] (map target)))" "map"))
      "parameter cannot reach another arity"))

(deftest named-function-binds-name-in-every-body
  (doseq [head ["fn" "fn*"]
          arguments ["[x] (map target)" "([x] x) ([x y] (map target))"]]
    (is (= #{:clj :cljs} (platforms-at (str "(" head " map " arguments ")") "map"))
        "function name reaches every arity body")))

(deftest letfn-names-reach-all-functions-and-body
  (doseq [source ["(letfn [(map [x] (map target)) (other [] nil)] nil)"
                  "(letfn [(other [] (map target)) (map [x] x)] nil)"
                  "(letfn [(map [x] x)] (map target))"]]
    (is (= #{:clj :cljs} (platforms-at source "map"))
        "mutually recursive name reaches functions and body")))

(deftest letfn-parameters-stay-in-their-own-arity
  (is (= #{:clj :cljs} (platforms-at "(letfn [(f ([map] (map target)) ([x y] x))] nil)" "map"))
      "parameter reaches its own function arity")
  (doseq [source ["(letfn [(f [map] map) (g [] (map target))] nil)"
                  "(letfn [(f [map] map)] (map target))"
                  "(letfn [(f ([map] map) ([x y] (map target)))] nil)"]]
    (is (empty? (scopes-at source "map"))
        "parameter stays within its own function arity")))

(deftest as-thread-name-binds-steps
  (is (= #{:clj :cljs} (platforms-at "(as-> value map (map target))" "map"))
      "thread name reaches steps")
  (is (= #{:clj :cljs} (platforms-at "(as-> value map (map target))" "value"))
      "first symbol conservatively counts as possible threaded name"))

(deftest as-thread-name-excludes-first-argument
  (is (empty? (scopes-at "(as-> (map target) map (f map))" "map"))
      "thread name starts after first argument"))

(deftest conditional-thread-inserts-as-thread-first-argument
  (is (= #{:clj :cljs}
         (platforms-at "(cond-> transform ready? (as-> map (vec (map target))))" "map"))
      "conditional thread supplies initial value before written name"))

(deftest methods-bind-parameters-in-body
  (doseq [source ["(reify P (run [this map] (map target)))"
                  "(deftype T [field] P (run [this map] (map target)))"
                  "(defrecord T [field] P (run [this map] (map target)))"
                  "(extend-type T P (run [this map] (map target)))"
                  "(extend-protocol P T (run [this map] (map target)))"
                  "(proxy [Object] [] (run [map] (map target)))"]]
    (is (= #{:clj :cljs} (platforms-at source "map"))
        "method parameter reaches method body")))

(deftest method-parameters-stay-in-their-own-method
  (is (empty? (scopes-at "(reify P (run [this map] map) (other [this] (map target)))" "map"))
      "parameter cannot reach sibling method"))

(deftest method-parameters-conservatively-cover-parameter-vector
  (is (= #{:clj :cljs} (platforms-at "(reify P (run [this {:keys [map] :or {map target}}] map))" "map"))
      "method defaults conservatively retain parameter bindings"))

(deftest protocol-signatures-introduce-no-body-scope
  (is (empty? (scopes-at "(defprotocol P (run [this map] target))" "map"))
      "signature introduces no executable body"))

(deftest method-behind-reader-conditional-binds-parameters
  (is (= #{:clj} (platforms-at "(reify P #?(:clj (run [this map] (map target))))" "map"))
      "conditional method binds on its active platform"))

(deftest method-behind-reader-splice-binds-parameters
  (is (= #{:cljs}
         (platforms-at "(reify P #?@(:cljs [(run [this map] (map target))]))" "map"))
      "spliced method binds on its active platform"))

(deftest conditional-binding-selects-platform
  (is (= #{:cljs} (platforms-at "(let [#?@(:cljs [map f])] (map target))" "map"))
      "spliced binding reaches only its platform")
  (is (= #{:clj} (platforms-at "(let [#?(:clj map :cljs other) f] (map target))" "map"))
      "conditional binding side selects its platform"))

(deftest conditional-destructuring-selects-platform
  (is (= #{:clj}
         (platforms-at "(let [{:keys [#?(:clj map :cljs other)]} data] (map target))" "map"))
      "conditional destructuring name reaches only its platform"))

(deftest conditional-parameter-selects-platform
  (is (= #{:cljs} (platforms-at "(fn [#?@(:cljs [map])] (map target))" "map"))
      "spliced parameter reaches only its platform"))

(deftest other-platform-binding-cannot-reach-call
  (is (empty? (scopes-at "(let [#?@(:cljs [is identity])] #?(:clj (is target)))" "is"))
      "clojurescript binding cannot reach clojure assertion"))

(deftest local-precedes-every-import-in-every-resolution-arity
  (doseq [imports [{:refers {"map" "library.core"}}
                   {:macro-refers {"map" "library.core"}}
                   {:refers {"map" "cljs.core"}}
                   {:refers {"map" "clojure.core"}}
                   {:refer-alls #{"library.core"}}]
          :let [loc (z/up (token-at "(let [map f] (map target))" "target"))]]
    (is (= 'map (heads/resolve-head loc imports))
        "bare local wins before import lookup")
    (is (nil? (heads/resolve-head loc imports #{'library.core/map 'cljs.core/map}))
        "local matches no imported candidate")
    (is (nil? (heads/resolve-head loc imports #{'library.core/map 'cljs.core/map} (constantly false)))
        "caller predicate cannot bypass shared scope model")))

(deftest caller-binding-predicate-precedes-import
  (is (nil? (heads/resolve-head (z/of-string "(map target)") {:refers {"map" "library.core"}}
                                #{'library.core/map} (constantly true)))
      "caller-known local wins before import lookup"))

(deftest qualified-head-bypasses-local-binding
  (is (= 'cljs.core/map (resolve-written "(let [map f] (clojure.core/map target))"))
      "local cannot shadow qualified var"))

(deftest per-platform-locals-precede-import-agreement
  (let [source "(ns app #?(:clj (:require [library.core :refer [map]])))
                (let [#?@(:cljs [map f])] (map target))"]
    (is (nil? (resolve-written source))
        "local and imported head disagree across platforms")
    (is (nil? (resolve-written source #{'library.core/map}))
        "candidate cannot bypass platform disagreement")))

(deftest clojurescript-only-binding-keeps-clojure-assertion
  (is (= 'clojure.test/is
         (resolve-written "(ns app #?(:clj (:require [clojure.test :refer [is]])))
                           (let [#?@(:cljs [is identity])] #?(:clj (is target)))"))
      "clojure assertion resolves without other platform binding"))

(deftest conditional-method-parameters-shadow-core-head
  (is (= 'not (resolve-written "(ns app) (reify P #?(:clj (run [this not] (not target))))"))
      "method parameter behind conditional shadows core"))

(deftest legacy-local-query-keeps-binding-declarations-conservative
  (let [loc (token-at "(fn [{:keys [^:local target]}] nil)" "target")]
    (is (heads/locally-bound? loc "target")
        "legacy query treats declaration as bound for existing callers")
    (is (= #{:clj :cljs} (into #{} (mapcat :platforms) (heads/binding-scopes loc "target")))
        "scope query conservatively includes parameter declarations")))

(deftest default-resolution-uses-clojurescript-scope
  (let [loc (z/up (token-at "(fn [#?@(:clj [map] :cljs [other])] (map target))" "target"))]
    (is (= 'cljs.core/map (heads/resolve-head loc nil))
        "default view ignores clojure-only parameter")
    (is (= 'cljs.core/map (heads/resolve-head loc nil #{'cljs.core/map} (constantly false)))
        "caller predicate and shared model use default view")))

(deftest method-name-cannot-change-parameter-slots
  (is (= #{:clj :cljs} (platforms-at "(reify P (let [this map] (map target)))" "map"))
      "method context takes precedence over binding-form spelling"))

(deftest signature-name-cannot-introduce-body-scope
  (is (empty? (scopes-at "(defprotocol P (fn [this map] target))" "map"))
      "function-like signature name introduces no body scope"))

(deftest conditional-binding-excludes-else-branch
  (doseq [head ["if-let" "if-some"]]
    (is (empty? (scopes-at (str "(" head " [map f] map (map target))") "map"))
        "conditional binding reaches then expression only")))

(deftest metadata-on-named-function-keeps-recursive-binding
  (is (= #{:clj :cljs} (platforms-at "(fn ^:private map [x] (map target))" "map"))
      "metadata preserves recursive function name"))

(deftest nested-reader-conditionals-select-binding-platform
  (is (= #{:clj}
         (platforms-at "(let [#?(:clj #?(:clj map :cljs other) :cljs another) f] (map target))" "map"))
      "nested selection preserves only matching binding name")
  (is (empty? (scopes-at "(let [#?(:clj #?(:cljs map :default other) :cljs another) f] (map target))" "map"))
      "unselected nested branch contributes no bindings"))

(deftest conditional-splice-keeps-as-thread-step-context
  (is (= #{:clj}
         (platforms-at "(cond-> value #?@(:clj [ready? (as-> map (map target))]))" "map"))
      "spliced conditional thread supplies first argument before binding name"))

(deftest conditional-thread-test-keeps-normal-as-thread-arguments
  (is (empty? (scopes-at "(cond-> value (as-> (map target) map (f map)) transform)" "map"))
      "condition position does not receive threaded argument"))

(deftest thread-initial-value-keeps-normal-as-thread-arguments
  (is (empty? (scopes-at "(-> (as-> (map target) map (f map)) transform)" "map"))
      "initial value does not receive threaded argument"))

(deftest metadata-wrapped-method-binds-parameters
  (is (= #{:clj :cljs} (platforms-at "(reify P ^:marked (run [this map] (map target)))" "map"))
      "metadata preserves method context"))

(deftest scope-results-identify-enclosing-forms-in-order
  (let [scopes (scopes-at "(let [map f] (fn [map] (map target)))" "map")]
    (is (= ["(fn [map] (map target))" "(let [map f] (fn [map] (map target)))"]
           (mapv #(z/string (:form %)) scopes))
        "scope results name nearest binding form first")))

(deftest method-behind-list-reader-splice-binds-parameters
  (is (= #{:clj}
         (platforms-at "(reify P #?@(:clj ((run [this map] (map target)))))" "map"))
      "list splice preserves method context"))

(deftest method-shaped-vector-introduces-no-parameters
  (let [source "[reify P (run [this map] target)]"]
    (is (empty? (scopes-at source "map"))
        "method-like call in vector introduces no locals")
    (is (not (heads/method-definition? (z/up (token-at source "target"))))
        "vector head does not establish method context")))

(deftest function-parameters-follow-mixin-calls
  (is (= #{:clj :cljs}
         (platforms-at "(rum/defc view < (rum/local 0 ::state) [map] (map target))" "map"))
      "mixin call before parameter vector introduces no arity"))

(deftest as-thread-initial-value-retains-its-own-binding
  (is (= #{:clj :cljs} (platforms-at "(-> (as-> source map (map target)) identity)" "map"))
      "initial expression has ordinary as-thread argument positions"))

(deftest as-thread-condition-retains-its-own-binding
  (is (= #{:clj :cljs} (platforms-at "(cond-> value (as-> source map (map target)) identity)" "map"))
      "conditional test has ordinary as-thread argument positions"))

(deftest as-thread-body-in-function-retains-its-own-binding
  (is (= #{:clj :cljs} (platforms-at "(fn [] (as-> source map (map target)))" "map"))
      "ordinary function body supplies no implicit argument"))

(deftest qualified-thread-heads-supply-as-thread-first-argument
  (doseq [source ["(clojure.core/-> value (as-> map (map target)))"
                  "(cljs.core/some-> value (as-> map (map target)))"
                  "(clojure.core/cond-> value ready? (as-> map (map target)))"]]
    (is (= #{:clj :cljs} (platforms-at source "map"))
        "qualified core thread has the same argument positions")))

(deftest thread-shaped-vector-supplies-no-implicit-argument
  (is (= #{:clj :cljs} (platforms-at "[-> value (as-> source map (map target))]" "map"))
      "vector contents preserve ordinary as-thread argument positions"))

(deftest catch-name-reaches-first-body-form
  (is (= #{:clj :cljs} (platforms-at "(try operation (catch Exception map (map target)))" "map"))
      "exception binding reaches first catch body form"))

(deftest array-map-bindings-reach-first-body-form
  (doseq [name ["index" "result"]]
    (is (= #{:clj :cljs} (platforms-at "(amap values index result target)" name))
        "array mapping binds index and result in body")))

(deftest legacy-local-query-keeps-other-platform-bindings-conservative
  (let [loc (token-at "(let [#?@(:cljs [map f])] #?(:clj (map target)))" "target")]
    (is (heads/locally-bound? loc "map")
        "legacy query retains bindings from any platform")
    (is (empty? (heads/binding-scopes loc "map"))
        "precise query excludes other platform binding")))

(deftest metadata-on-binding-vector-preserves-sequential-scope
  (is (= #{:clj :cljs} (platforms-at "(let ^:marked [map f] (map target))" "map"))
      "metadata preserves binding vector slots"))

(deftest metadata-on-letfn-containers-preserves-function-name
  (is (= #{:clj :cljs}
         (platforms-at "(letfn ^:marked [^:marked (map [x] x)] (map target))" "map"))
      "metadata preserves local function declarations"))

(deftest metadata-on-letfn-specification-preserves-parameters
  (is (= #{:clj :cljs}
         (platforms-at "(letfn [^:marked (local [map] (map target))] (local f))" "map"))
      "metadata preserves local function parameter body"))

(deftest metadata-on-arity-list-preserves-parameters
  (is (= #{:clj :cljs}
         (platforms-at "(fn ^:marked ([map] (map target)) ([other extra] other))" "map"))
      "metadata preserves each arity's parameter vector"))

(deftest signature-declarations-remain-visible-to-legacy-query
  (let [loc (token-at "(defprotocol P (run [this target]))" "target")]
    (is (heads/locally-bound? loc "target")
        "legacy query recognizes parameter declaration")
    (is (empty? (heads/binding-scopes loc "target"))
        "signature declaration introduces no executable scope")))

(defn- resolve-form [source form]
  (heads/resolve-head (token-at source form) (parser/find-ns-info (z/of-string source))))

(deftest with-redefs-names-shadow-core-heads
  (let [source "(with-redefs [not identity] (not (= 1 2)))"
        loc (token-at source "(not (= 1 2))")]
    (is (= 'not (resolve-form source "(not (= 1 2))"))
        "redefined var hides core head")
    (is (heads/locally-bound? loc "not")
        "legacy query retains redefined var")
    (is (heads/bound-below? loc (z/up (z/up loc)) "not")
        "legacy query sees redefinition below ancestor")))

(deftest parameter-defaults-see-earlier-parameters
  (doseq [source ["(fn [map {:keys [x] :or {x (map :a)}}] x)"
                  "(defn f [map {:keys [x] :or {x (map :a)}}] x)"
                  "(fn ([other] other) ([map {:keys [x] :or {x (map :a)}}] x))"
                  "(defn f ([other] other) ([map {:keys [x] :or {x (map :a)}}] x))"]]
    (is (= 'map (resolve-form source "(map :a)"))
        "earlier parameter hides core in destructuring default")))

(deftest named-function-defaults-see-recursive-name
  (doseq [source ["(fn map [n {:keys [x] :or {x (if (pos? n) (map 0 {:x :a}) nil)}}] x)"
                  "(fn map ([n] n) ([n {:keys [x] :or {x (map 0 {:x :a})}}] x))"]]
    (is (= 'map (resolve-form source "(map 0 {:x :a})"))
        "recursive name hides core in parameter defaults")))

(deftest are-template-bindings-exclude-data-rows
  (let [source "(ns app (:require [clojure.core :refer [map]]))
                (are [map] (seq map) (map identity [1 2]))"]
    (is (= 'cljs.core/map (resolve-form source "(map identity [1 2])"))
        "template binding leaves data row import visible")
    (is (= 'map (resolve-form "(are [map] (map identity [1 2]) data)" "(map identity [1 2])"))
        "template binding hides core inside template")))

(deftest array-reduction-bindings-exclude-initializer
  (let [source "(ns app (:require [clojure.core :refer [map]]))
                (areduce xs i map (map identity [1 2]) map)"]
    (is (= 'cljs.core/map (resolve-form source "(map identity [1 2])"))
        "accumulator initializer retains imported map"))
  (doseq [name ["i" "map"]]
    (is (= (symbol name)
           (resolve-form (str "(areduce xs i map initial (" name " xs))") (str "(" name " xs)")))
        "index and accumulator bind in reduction expression")
    (is (= (symbol "cljs.core" name)
           (resolve-form (str "(areduce xs i map (" name " xs) map)") (str "(" name " xs)")))
        "index and accumulator stay outside initializer")))

(deftest untracked-reader-branches-retain-enclosing-bindings
  (doseq [source ["(ns app) (let [map identity] #?(:bb (map :a)))"
                  "(ns app) (let [map identity] #?(:clj (other) :bb (map :a)))"
                  "(ns app) (let [map identity] #?@(:bb [(map :a)]))"
                  "(ns app) #?(:bb (let [map identity] (map :a)))"]]
    (is (= 'map (resolve-form source "(map :a)"))
        "untracked branch retains unconditional local"))
  (doseq [platform [":clj" ":cljs"]
          branch ["#?(:bb (map :a))" "#?@(:bb [(map :a)])"]]
    (is (nil? (resolve-form (str "(ns app) (let [#?@(" platform " [map identity])] " branch ")") "(map :a)"))
        "untracked branch requires agreement across platform bindings"))
  (is (= 'cljs.core/map (resolve-form "(ns app) (let [map #?(:bb (map :a))] map)" "(map :a)"))
      "untracked initializer stays outside its own binding"))

(deftest shorthand-function-binding-forms-shadow-core-heads
  (let [source "#(let [map (fn [f xs] xs)] (vec (map str %)))"
        loc (token-at source "(map str %)")]
    (is (= 'map (resolve-form source "(map str %)"))
        "shorthand function retains enclosing let binding")
    (is (heads/locally-bound? loc "map")
        "legacy query recognizes shorthand binding form")
    (is (heads/bound-below? loc (z/up (z/up (z/up loc))) "map")
        "legacy query recognizes shorthand binding below ancestor")))

(deftest destructuring-defaults-see-earlier-locals
  (let [source "(let [[map {:keys [x] :or {x (map :a)}}] [identity {}]] x)"
        loc (token-at source "(map :a)")]
    (is (= 'map (resolve-form source "(map :a)"))
        "earlier destructured local hides core in default")
    (is (= #{:clj :cljs} (into #{} (mapcat :platforms) (heads/binding-scopes loc "map")))
        "binding pattern belongs to its own region")))

(deftest let-like-patterns-cover-defaults-without-covering-initializers
  (doseq [head ["let" "loop" "for" "with-let"]
          :let [source (str "(ns app (:require [library.core :refer [map]])) (" head
                            " [{:keys [map x] :or {x (map :default)}} (map :initial)] x)")]]
    (is (= 'map (resolve-form source "(map :default)"))
        "uncertain default retains local before import")
    (is (= 'library.core/map (resolve-form source "(map :initial)"))
        "initializer remains outside its own pattern region")))

(deftest shorthand-method-parents-retain-parameters
  (let [source "#(reify P (run [this not] (not (= 1 2))))"]
    (is (= 'not (resolve-form source "(not (= 1 2))"))
        "shorthand method parent keeps local head")
    (is (heads/locally-bound? (token-at source "(not (= 1 2))") "not")
        "legacy query keeps shorthand method parameter")
    (is (= 'map (resolve-form "#(-> % (as-> map (map :a)))" "(map :a)"))
        "shorthand threading parent keeps local head")))

(deftest shorthand-contexts-preserve-binding-families
  (doseq [[source form name]
          [["#(as-> % map (map :a))" "(map :a)" 'map]
           ["#(let [[map {:keys [x] :or {x (map :a)}}] %] x)" "(map :a)" 'map]
           ["#(extend-type T P #?(:cljs (run [this not] (not %))))" "(not %)" 'not]]]
    (is (= name (resolve-form source form))
        "shorthand context preserves method, thread and pattern bindings")))

(deftest nested-threading-retains-as-thread-name
  (is (= 'map (resolve-form "(-> identity (cond-> true (as-> map (map :a))))" "(map :a)"))
      "implicit nested thread value cannot hide written name"))

(deftest as-thread-symbols-bind-without-parent-position-inference
  (doseq [source ["(as-> map other (map :a))"
                  "(as-> value map (map :a))"
                  "(custom-thread value (as-> map (map :a)))"
                  "(->> value (as-> map (map :a)))"
                  "(cond->> value true (as-> map (map :a)))"]]
    (is (= 'map (resolve-form source "(map :a)"))
        "either initial symbol may bind remaining arguments"))
  (is (= 'cljs.core/map (resolve-form "(as-> (map :a) map (f map))" "(map :a)"))
      "later symbol cannot reach earlier argument"))

(deftest unknown-reader-binding-slots-remain-local
  (let [source "(ns app) (let [#?@(:bb [map identity])] #?(:bb (map :a)))"
        loc (token-at source "(map :a)")]
    (is (= 'map (resolve-form source "(map :a)"))
        "untracked binding hides core in another untracked reader")
    (is (= #{:clj :cljs} (into #{} (mapcat :platforms) (heads/binding-scopes loc "map")))
        "untracked binding counts on both platforms")
    (is (heads/locally-bound? loc "map")
        "legacy local query keeps untracked binding")
    (is (heads/bound-below? loc (z/up (z/up (z/up (z/up loc)))) "map")
        "legacy ancestor query keeps untracked binding")))

(deftest unknown-reader-features-preserve-binding-families
  (doseq [feature [":bb" ":default" ":default-only" ":custom"]
          shape ["(let [#?(FEATURE map :clj other :cljs another) identity] (map :a))"
                 "(let [#?@(FEATURE [map identity] :clj [other f]) next (map :a)] next)"
                 "(fn [{:keys [#?(FEATURE map :cljs other)]}] (map :a))"
                 "(let [#?@(FEATURE [#?(:custom map) identity])] (map :a))"]
          :let [source (.replace shape "FEATURE" feature)
                loc (token-at source "(map :a)")]]
    (is (= 'map (resolve-form source "(map :a)"))
        "unknown feature keeps local through conditional, splice and destructuring")
    (is (= #{:clj :cljs} (into #{} (mapcat :platforms) (heads/binding-scopes loc "map")))
        "possible unknown binding reaches every platform")
    (is (heads/locally-bound? loc "map")
        "legacy query keeps every unknown binding shape")))

(deftest missing-platform-context-keeps-unknown-namespace-fallback
  (let [source "#?(:cljs (ns app)) (map identity xs)"
        loc (token-at source "(map identity xs)")
        info (parser/find-ns-info (z/of-string source))]
    (is (nil? (heads/resolve-head loc info))
        "missing clojure context cannot establish core agreement")
    (is (nil? (heads/resolve-head loc info #{'cljs.core/map}))
        "candidate resolution retains unknown namespace fallback")))

(deftest missing-platform-contexts-cannot-establish-import-agreement
  (doseq [platform [":clj" ":cljs"]
          :let [source (str "#?(" platform " (ns app (:require [clojure.core :refer [map]]))) (map :a)")
                loc (token-at source "(map :a)")
                info (parser/find-ns-info (z/of-string source))]]
    (is (nil? (heads/resolve-head loc info))
        "either missing context prevents agreement with explicit import")
    (is (nil? (heads/resolve-head loc info #{'cljs.core/map} (constantly false)))
        "caller predicate preserves unknown context fallback")))

(deftest untracked-regions-retain-written-nested-branches
  (doseq [feature [":bb" ":default-only" ":custom"]
          platform [":clj" ":cljs"]
          wrapper ["#?(FEATURE #?(PLATFORM (map :a)))"
                   "#?@(FEATURE [#?(PLATFORM (map :a))])"]
          :let [branch (-> wrapper (.replace "FEATURE" feature) (.replace "PLATFORM" platform))
                source (str "(ns app) (let [map identity] " branch ")")
                loc (token-at source "(map :a)")]]
    (is (= 'map (resolve-form source "(map :a)"))
        "untracked region retains local inside written nested branch")
    (is (= #{:clj :cljs} (into #{} (mapcat :platforms) (heads/binding-scopes loc "map")))
        "written nested region keeps both platform bindings possible")))

(deftest metadata-wrapped-conditional-arity-keeps-recursive-name
  (let [source "(ns app) (fn map ^:marked #?(:clj [x] :cljs [x]) (map :a))"
        loc (token-at source "(map :a)")
        info (parser/find-ns-info (z/of-string source))]
    (is (= 'map (heads/resolve-head loc info))
        "unrecognized arity keeps recursive name local")
    (is (nil? (heads/resolve-head loc info #{'cljs.core/map}))
        "unrecognized arity cannot resolve recursive name to core")))

(deftest twenty-unknown-parameter-readers-use-conservative-union
  (let [parameters (apply str (for [i (range 20)]
                                (str "#?(:clj a" i " :default " (if (= i 19) "map" (str "b" i)) ") ")))
        source (str "(ns app (:require [library.core :refer [map]])) (fn [" parameters "] (map :a))")
        loc (token-at source "(map :a)")
        info (parser/find-ns-info (z/of-string source))]
    (doseq [name (concat (map #(str "a" %) (range 20)) (map #(str "b" %) (range 19)) ["map"])]
      (is (= #{:clj :cljs} (into #{} (mapcat :platforms) (heads/binding-scopes loc name)))
          "every written parameter branch binds on both platforms"))
    (is (= 'map (heads/resolve-head loc info))
        "conservative union keeps possible parameter before import")
    (is (nil? (heads/resolve-head loc info #{'library.core/map 'cljs.core/map}))
        "conservative union matches no imported candidate")
    (is (= 'inc (resolve-form (str "(fn [" parameters "] (inc 1))") "(inc 1)"))
        "fallback reads every name in form as possibly bound")))

(deftest reader-alternative-budget-preserves-small-exact-scopes
  (doseq [[readers expected] [[3 'library.core/map] [4 'map]]
          :let [source (str "(ns app (:require [library.core :refer [map]])) (let [map (map :a) "
                            (apply str (repeat readers "#?@(:custom [other identity]) ")) "] map)")]]
    (is (= expected (resolve-form source "(map :a)"))
        "eight views keep initializer exact and larger products bind across whole form")))

(deftest unknown-reader-scope-constructions-grow-linearly
  (doseq [readers [10 20 40]
          :let [source (str "(fn [" (apply str (repeat readers "#?(:clj a :default b) ")) "] (map :a))")
                loc (token-at source "(map :a)")
                constructions (atom 0)
                method-definition? heads/method-definition?]]
    (with-redefs [heads/method-definition? (fn [form]
                                             (when (> (swap! constructions inc) (* 2 readers))
                                               (throw (ex-info "scope construction budget exceeded" {})))
                                             (method-definition? form))]
      (is (= 'map (heads/resolve-head loc {}))
          "fallback binds body head while constructing bounded scopes"))
    (is (<= 1 @constructions (* 2 readers))
        "public method recognition counts at most linear form-scope constructions")))

(deftest conservative-union-keeps-reader-splice-binding-names
  (let [readers (apply str (for [i (range 20)] (str "#?@(:custom [local" i " identity]) ")))
        source (str "(let [" readers " map (map :a)] (inc 1))")]
    (is (= 'map (resolve-form source "(map :a)"))
        "fallback binding covers its own initializer")
    (is (= 'inc (resolve-form source "(inc 1)"))
        "fallback binds body names too")
    (doseq [i (range 20)]
      (is (heads/locally-bound? (token-at source "(inc 1)") (str "local" i))
          "fallback retains every spliced binding"))))

(deftest conservative-union-keeps-conditional-parameter-vectors
  (let [parameters (str "#?(" (apply str (for [i (range 9)] (str ":feature" i " [p" i "] "))) ")")]
    (doseq [i (range 9)
            head ["fn" "fn recurse"]
            :let [source (str "(" head " " parameters " (p" i " :a))")]]
      (is (= (symbol (str "p" i)) (resolve-form source (str "(p" i " :a)")))
          "fallback retains parameters from every vector alternative"))
    (is (= 'map (resolve-form (str "(fn map " parameters " (map :a))") "(map :a)"))
        "fallback retains recursive function name")))

(deftest conservative-union-keeps-multi-arity-parameters
  (let [parameters (apply str (repeat 20 "#?(:clj a :default b) "))
        source (str "(defn f ([" parameters "] a) ([map] (map :a)))")]
    (is (= 'map (resolve-form source "(map :a)"))
        "fallback retains names from every arity")))

(deftest conservative-union-keeps-letfn-slots
  (let [parameters (apply str (repeat 20 "#?(:clj a :default b) "))
        source (str "(letfn [(map [" parameters "] (inc 1)) (other [x] (map :a))] (inc 2))")]
    (is (= 'map (resolve-form source "(map :a)"))
        "fallback retains mutually recursive names")
    (is (= 'inc (resolve-form source "(inc 2)"))
        "fallback binds function body symbols too")))

(deftest conservative-union-keeps-method-parameters
  (let [parameters (apply str (repeat 20 "#?(:clj a :default map) "))
        source (str "(reify P (run [this " parameters "] (map :a)))")]
    (is (= 'map (resolve-form source "(map :a)"))
        "fallback retains method parameter alternatives")))

(deftest reader-alternative-budget-counts-every-feature
  (doseq [[features expected] [[7 'library.core/map] [8 'map]]
          :let [reader (str "#?(" (apply str (for [i (range features)] (str ":feature" i " other "))) ")")
                source (str "(ns app (:require [library.core :refer [map]])) (let [map (map :a) " reader " identity] map)")]]
    (is (= expected (resolve-form source "(map :a)"))
        "ordinary projection and feature branches share the eight-view budget")))

(deftest conservative-union-keeps-fixed-binding-slots
  (let [reader (str "#?(" (apply str (for [i (range 9)] (str ":feature" i " map "))) ")")]
    (doseq [template ["(as-> identity SLOT (map :a))"
                      "(catch Exception SLOT (map :a))"
                      "(this-as SLOT (map :a))"
                      "(amap xs SLOT result (map :a))"
                      "(areduce xs index SLOT initial (map :a))"
                      "(are [SLOT] (map :a) identity)"]
            :let [source (.replace template "SLOT" reader)]]
      (is (= 'map (resolve-form source "(map :a)"))
          "fallback retains conditional names in fixed binding slots"))
    (doseq [head ["deftype" "defrecord"]
            :let [fields (.replace reader " map " " [map] ")
                  source (str "(" head " T " fields " P (run [this] (map :a)))")]]
      (is (= 'map (resolve-form source "(map :a)"))
          "fallback retains conditional field names"))))

(deftest conservative-union-binds-every-defmethod-name
  (let [parameters (apply str (repeat 20 "#?(:clj a :default map) "))
        source (str "(defmethod render [inc] [" parameters "] (map :a) (inc 1))")]
    (is (= 'map (resolve-form source "(map :a)"))
        "fallback reads parameters after dispatch value")
    (is (= 'inc (resolve-form source "(inc 1)"))
        "fallback binds every name in defmethod")))

(deftest conservative-union-keeps-custom-function-parameters
  (let [parameters (apply str (repeat 20 "#?(:clj a :default map) "))
        source (str "(custom/defwidget render [" parameters "] (map :a))")]
    (is (= 'map (resolve-form source "(map :a)"))
        "fallback retains parameters of custom definition forms")))

(deftest conservative-union-keeps-keyed-keyword-readers
  (let [readers (apply str (for [i (range 20)]
                             (str "#?(:clj :plain" i " :default :" (if (= i 19) "map" (str "other" i)) ") ")))
        source (str "(fn [{:keys [" readers "]}] (map :a))")]
    (is (= 'map (resolve-form source "(map :a)"))
        "fallback retains keyword destructuring names from unknown branches")
    (doseq [name (concat (map #(str "plain" %) (range 20)) (map #(str "other" %) (range 19)) ["map"])]
      (is (heads/locally-bound? (token-at source "(map :a)") name)
          "fallback retains every keyed branch name"))))

(deftest conservative-union-binds-fixed-slot-body-symbols
  (let [reader (str "#?(" (apply str (for [i (range 9)] (str ":feature" i " local "))) ")")]
    (doseq [template ["(as-> identity SLOT (inc 1))"
                      "(amap xs SLOT result (inc 1))"
                      "(areduce xs index SLOT inc (inc 1))"]
            :let [source (.replace template "SLOT" reader)]]
      (is (= 'inc (resolve-form source "(inc 1)"))
          "fallback reads every name in form as possibly bound"))))

(def ^:private four-empty-splices "#?@(:a []) #?@(:b []) #?@(:c []) #?@(:d [])")

(defn- resolve-with-library-map [body target]
  (let [source (str "(ns app (:require [library.core :refer [map]])) " body)]
    (heads/resolve-head (token-at source target) (parser/find-ns-info (z/of-string source)))))

(deftest conservative-union-keeps-bindings-shifted-by-splices
  (is (= 'map (resolve-with-library-map (str "(let " four-empty-splices " [map identity] (map :a))") "(map :a)"))
      "binding vector after splices stays local"))

(deftest conservative-union-keeps-conditional-arity-parameters
  (is (= 'map (resolve-with-library-map
               (str "(defn f (#?(:clj [map] :cljs [map]) (map :a)) ([" four-empty-splices "] nil))")
               "(map :a)"))
      "conditional arity opening stays local beside fallback arity"))

(deftest conservative-union-reads-conditional-letfn-vector
  (is (= 'map (resolve-with-library-map
               (str "(letfn #?(:default [(map [" four-empty-splices "] nil)]) (map :a))")
               "(map :a)"))
      "conditional letfn vector resolves without crashing"))

(deftest conservative-union-keeps-keyed-names-across-alternatives
  (is (= 'map (resolve-with-library-map
               "(fn [{:keys #?(:a [:x] :b [:map] :c [] :d [] :e [] :f [] :g [] :h [])}] (map :a))"
               "(map :a)"))
      "keyed name from any alternative stays local"))

(deftest conservative-union-excludes-nonbinding-forms
  (let [reader (str "#?(" (apply str (for [i (range 9)] (str ":feature" i " [map] "))) ")")
        source (str "(do " reader " (map :a))")]
    (is (= 'cljs.core/map (resolve-form source "(map :a)"))
        "fallback cannot turn body vectors into function parameters")))

(deftest reader-count-budget-bounds-nested-alternatives
  (let [reader "#?@(:one [#?@(:two [#?@(:three [#?@(:four [other identity])])])])"
        source (str "(ns app (:require [library.core :refer [map]])) (let [map (map :a) " reader "] map)")]
    (is (= 'map (resolve-form source "(map :a)"))
        "four nested unknown readers use union even with fewer than eight views")))

(deftest sequential-pattern-scope-is-only-possible
  (let [scopes (filter #(= :cljs (:platform %)) (heads/form-binding-scopes (z/of-string "(let [x nil] x)")))]
    (is (= [true nil] (mapv :possible? scopes))
        "declaration pattern can only possibly shadow defaults")
    (is (identical? (:binding (first scopes)) (:binding (second scopes)))
        "pattern and body identify the same binding")))

(deftest function-pattern-scope-is-only-possible
  (is (= [true nil]
         (->> "(fn [x] x)" z/of-string heads/form-binding-scopes
              (filter #(= :cljs (:platform %))) (mapv :possible?)))
      "parameter pattern can only possibly shadow defaults"))

(deftest as-thread-scopes-are-only-possible
  (is (every? :possible? (heads/form-binding-scopes (z/of-string "(as-> value x x)")))
      "either leading symbol can only possibly shadow"))

(deftest unknown-feature-scopes-are-only-possible
  (is (every? :possible? (heads/form-binding-scopes (z/of-string "(let [#?@(:unknown [x nil] :cljs [])] x)")))
      "unknown feature alternatives can only possibly shadow"))

(deftest whole-form-union-scope-is-only-possible
  (is (every? :possible?
              (heads/form-binding-scopes
               (z/of-string "(let [a #?(:a nil) b #?(:b nil) c #?(:c nil) d #?(:d nil)] a)")))
      "whole form fallback can only possibly shadow"))

(deftest sequential-body-ranges-exclude-own-initializer
  (let [scopes (->> "(let [x first-value y second-value] body)" z/of-string heads/form-binding-scopes
                    (filter #(= :cljs (:platform %))))]
    (is (= [[["x" "x"]] [["y" "body"]] [["y" "y"]] [["body" "body"]]]
           (mapv #(mapv (fn [pair] (mapv str pair)) (:region-ranges %)) scopes))
        "ranges keep pattern and later forms separate from own initializer")))

(deftest sequential-body-ranges-reach-last-form
  (let [scopes (->> "(let [x nil] first-body last-body)" z/of-string heads/form-binding-scopes
                    (filter #(and (= :cljs (:platform %)) (not (:possible? %)))))]
    (is (= [[["first-body" "last-body"]]]
           (mapv #(mapv (fn [pair] (mapv str pair)) (:region-ranges %)) scopes))
        "sequential scope reaches every body form")))

(deftest sequential-ranges-without-body-reach-last-initializer
  (let [scopes (->> "(let [x nil y later-value])" z/of-string heads/form-binding-scopes
                    (filter #(and (= :cljs (:platform %)) (not (:possible? %)))))]
    (is (= [[["y" "later-value"]] []]
           (mapv #(mapv (fn [pair] (mapv str pair)) (:region-ranges %)) scopes))
        "sequential scope reaches later initializer without body forms")))

(deftest letfn-name-ranges-reach-last-body-form
  (let [scope (->> "(letfn [(f [] nil)] first-body last-body)" z/of-string heads/form-binding-scopes
                   (filter #(and (= :cljs (:platform %)) (= #{"f"} (:names %)))) first)]
    (is (= [["(f [] nil)" "last-body"]]
           (mapv (fn [pair] (mapv str pair)) (:region-ranges scope)))
        "letfn names reach every body form")))

(deftest body-endpoints-preserve-reader-uncertainty-budget
  (let [source (str "(let [x nil] " (apply str (repeat 40 "nil "))
                    "#?(:a nil) #?(:b nil) #?(:c nil) #?(:d nil) (map identity xs))")
        form (z/of-string source)
        call (-> form z/down z/rightmost)
        shared-info (parser/find-ns-info form)]
    (binding [parser/*file-memo* (java.util.HashMap.)]
      (is (= 'cljs.core/map (heads/resolve-head call shared-info))
          "body readers do not change head resolution in shared source")
      (doall (heads/form-binding-scopes form))
      (is (= 'cljs.core/map (heads/resolve-head call shared-info))
          "hint scope discovery cannot change later head resolution"))
    (binding [parser/*file-memo* (java.util.HashMap.)]
      (doall (heads/form-binding-scopes form))
      (is (= 'cljs.core/map (heads/resolve-head call shared-info))
          "hint traversal before resolution cannot consume its uncertainty budget"))))

(deftest repeated-let-clauses-reuse-body-endpoint
  (let [clauses 200
        form (z/of-string (str "(for [x xs " (apply str (repeat clauses ":let [a 0] ")) "] x)"))
        traversed (atom 0)
        endpoint last]
    (with-redefs [clojure.core/last (fn [xs]
                                      (swap! traversed + (count xs))
                                      (endpoint xs))]
      (is (= (* 4 (inc clauses)) (count (heads/form-binding-scopes form)))
          "each platform retains pattern and body scopes for every binding")
      (is (<= @traversed (* 10 clauses))
          "endpoint traversal grows linearly across repeated let clauses"))))

(deftest untracked-body-endpoints-preserve-reader-uncertainty-budget
  (let [source (str "(let [x nil] " (apply str (repeat 40 "nil "))
                    "#?(:a nil) #?(:b nil) #?(:c nil) #?(:d nil) #?(:e (map identity xs)))")
        call (z/up (token-at source "map"))]
    (is (= 'cljs.core/map (heads/resolve-head call (parser/find-ns-info (z/of-string source))))
        "untracked branch resolution retains main traversal budget")))

(deftest as-thread-body-endpoints-preserve-reader-uncertainty-budget
  (let [source (str "(as-> value x " (apply str (repeat 40 "nil "))
                    "#?(:a nil) #?(:b nil) #?(:c nil) #?(:d nil) (map identity xs))")
        call (-> source z/of-string z/down z/rightmost)]
    (is (= 'cljs.core/map (heads/resolve-head call (parser/find-ns-info (z/of-string source))))
        "direct scope construction cannot discover extra body readers")))
