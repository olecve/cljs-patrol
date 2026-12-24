(ns cljs-patrol.parser-test
  (:require
   [cljs-patrol.disk :as disk]
   [cljs-patrol.fs :as fs]
   [cljs-patrol.group :as group]
   [cljs-patrol.groups.a11y :as a11y]
   [cljs-patrol.groups.idioms :as idioms]
   [cljs-patrol.groups.re-frame :as re-frame]
   [cljs-patrol.hiccup :as hiccup]
   [cljs-patrol.memory-fs :as memory-fs]
   [cljs-patrol.parser :as parser]
   [cljs-patrol.temp-dir :as temp-dir]
   [cljs-patrol.temp-project :as temp-project]
   [cljs-patrol.timings :as timings]
   [clojure.string :as str]
   [clojure.test :refer [deftest is testing]]
   [rewrite-clj.zip :as z])
  (:import
   (java.nio.file
    Files
    OpenOption
    Path)
   (java.nio.file.attribute
    FileAttribute)
   (java.util.function
    LongSupplier)))

(deftest resolve-kw-test
  (testing "plain keyword"
    (is (= :plain (parser/resolve-kw ":plain" "my.ns" {}))))

  (testing "qualified keyword passes through unchanged"
    (is (= :other.ns/name (parser/resolve-kw ":other.ns/name" "my.ns" {}))))

  (testing "auto-resolved local keyword"
    (is (= :my.ns/local (parser/resolve-kw "::local" "my.ns" {}))))

  (testing "auto-resolved aliased keyword"
    (is (= :full.ns/name (parser/resolve-kw "::alias/name" "my.ns" {"alias" "full.ns"}))))

  (testing "unknown alias returns nil"
    (is (nil? (parser/resolve-kw "::unknown/name" "my.ns" {})))))

(deftest resolve-sym-test
  (testing "unqualified symbol resolves to current ns"
    (is (= :my.ns/fn-name (parser/resolve-sym "fn-name" "my.ns" {}))))

  (testing "aliased symbol resolves via alias map"
    (is (= :full.ns/fn-name (parser/resolve-sym "alias/fn-name" "my.ns" {"alias" "full.ns"}))))

  (testing "unknown alias returns nil"
    (is (nil? (parser/resolve-sym "unknown/fn-name" "my.ns" {})))))

(deftest reader-conditional-branch-selection
  (doseq [[source expected] [["#?(:clj jvm :cljs script :default fallback)" 'script]
                             ["#?(:clj jvm :default fallback :cljs script)" 'fallback]
                             ["#?@(:clj [jvm] :cljs [script])" '[script]]
                             ["#?(:clj jvm)" nil]
                             ["#js (:cljs script)" nil]
                             ["#js [:cljs script]" nil]]]
    (is (= expected (some-> source z/of-string (parser/reader-conditional-branch #{":cljs"}) z/sexpr))
        source)))

(defn- view-form [source]
  (-> source z/of-string parser/cljs-view z/sexpr))

(deftest clj-view-selects-platform-branches
  (doseq [[source expected]
          [["#?(:clj jvm :cljs script :default fallback)" 'jvm]
           ["#?(:default fallback :clj jvm)" 'jvm]
           ["#?(:cljs script :default fallback)" 'fallback]
           ["[before #?(:cljs script :bb other) after]" '[before after]]
           ["[before #?@(:clj ^:outer ^:inner [x y] :cljs [script]) after]" '[before x y after]]
           ["#?(:clj [#?(:clj x :cljs a) #?@(:clj [#?(:clj y) #?(:default z)])])" '[x y z]]
           ["['#?(:cljs x) ^:m #?(:cljs y) @#?(:cljs z) #'#?(:cljs w) kept]" '[kept]]]]
    (is (= expected (-> source z/of-string parser/clj-view z/sexpr))
        "clj projection follows platform selection and splice semantics"))
  (is (= "" (-> "#?(:cljs script)" z/of-string parser/clj-view z/root-string))
      "unmatched only form disappears"))

(deftest clj-view-preserves-written-source
  (is (= "[; note\n #_#?(:clj ignored) #js [kept]]"
         (-> "[; note\n #_#?(:clj ignored) #js [#?(#_:clj #_discarded :cljs script :clj kept)]]"
             z/of-string parser/clj-view z/root-string))
      "comments and discarded forms remain written while other reader macros retain their structure"))

(deftest clj-view-keeps-node-positions
  (let [view (-> "[before\n #?(:clj [x] :cljs [y])\n #?@(:clj [z])\n after]" z/of-string parser/clj-view)]
    (is (= '[before [x] z after] (z/sexpr view))
        "clj branch and splice contribute their forms")
    (is (= [[[1 1] [4 8]] [[1 2] [1 8]] [[2 10] [2 13]]
            [[2 11] [2 12]] [[3 12] [3 13]] [[4 2] [4 7]]]
           (->> view parser/descendant-locs (cons view) (mapv parser/position-span)))
        "retained containers and tokens preserve original source spans")))

(deftest cljs-view-selects-cljs-branch
  (is (= 'script (view-form "#?(:clj jvm :cljs script :default fallback)"))))

(deftest cljs-view-prefers-cljs-over-default
  (is (= 'script (view-form "#?(:default fallback :cljs script)"))))

(deftest cljs-view-falls-back-to-default
  (is (= 'fallback (view-form "#?(:clj jvm :default fallback)"))))

(deftest cljs-view-removes-unmatched-conditional
  (is (= '[before after] (view-form "[before #?(:clj jvm :bb babashka) after]")))
  (is (= "" (-> "#?(:clj jvm)" z/of-string parser/cljs-view z/root-string))
      "file can lose its only form"))

(deftest cljs-view-splices-vector
  (is (= '[before x y after] (view-form "[before #?@(:clj [jvm] :cljs [x y]) after]"))))

(deftest cljs-view-splices-list
  (is (= '(f x y z) (view-form "(f #?@(:default (x y)) z)"))))

(deftest cljs-view-splices-collection-under-metadata
  (is (= '[x y] (view-form "[#?@(:cljs ^:outer ^:inner [x y])]"))))

(deftest cljs-view-projects-nested-conditionals
  (is (= '[x y z]
         (view-form "#?(:cljs [#?(:clj a :cljs x) #?@(:cljs [#?(:cljs y) #?(:default z)])])"))))

(deftest cljs-view-keeps-other-reader-macros
  (is (= "#js [x]" (-> "#js [#?(:cljs x)]" z/of-string parser/cljs-view z/root-string))))

(deftest cljs-view-keeps-comments-and-discards
  (is (= "[; note\n #_dropped kept]"
         (-> "[; note\n #_dropped #?(:cljs kept)]" z/of-string parser/cljs-view z/root-string))))

(deftest cljs-view-ignores-discarded-branches
  (is (= 'script (view-form "#?(; choices\n #_:cljs #_discarded :clj jvm :cljs script)"))))

(deftest cljs-view-keeps-discarded-form-as-written
  (is (= "#_#?(:clj [:img]) [:img]" (-> "#_#?(:clj [:img]) [:img]" z/of-string parser/cljs-view z/root-string))))

(deftest cljs-view-drops-wrapper-whose-form-disappears
  (doseq [source ["['#?(:clj a) b]" "[^:m #?(:clj x) b]" "[@#?(:clj a) b]" "[#'#?(:clj a) b]"]]
    (is (= '[b] (view-form source))
        source)))

(deftest cljs-view-keeps-node-positions
  (let [source "[before\n #?(:clj [:img] :cljs [:img #?(:cljs x)])\n #?@(:cljs [y z])\n after]"
        original (z/of-string source)
        view (parser/cljs-view original)
        original-nodes (->> (iterate z/next original)
                            (take-while (complement z/end?))
                            (map z/node)
                            (group-by #(select-keys (meta %) [:row :col :end-row :end-col])))
        retained (cons view (parser/descendant-locs view))]
    (is (= '[before [:img x] y z after] (z/sexpr view)))
    (is (= [[[1 1] [4 8]]
            [[1 2] [1 8]]
            [[2 23] [2 41]]
            [[2 24] [2 28]]
            [[2 38] [2 39]]
            [[3 13] [3 14]]
            [[3 15] [3 16]]
            [[4 2] [4 7]]]
           (map parser/position-span retained))
        "parents, selected branches, nested forms, spliced children and siblings keep source spans")
    (is (every? #(contains? original-nodes (select-keys (meta (z/node %)) [:row :col :end-row :end-col])) retained)
        "all four position keys come from the original node metadata")))

(defn- analyze-source
  ([file source groups] (analyze-source file source groups nil))
  ([file source groups recorder]
   (with-open [file-system (memory-fs/unix)]
     (let [path (memory-fs/path file-system (str "/work/" file))]
       (memory-fs/write! path source)
       (parser/analyze-file path groups recorder)))))

(deftest cljc-discarded-conditional-does-not-stop-analysis
  (let [parsed (analyze-source "views.cljc" "(ns app)\n#_#?(:clj [:img])\n[:img]" [a11y/group])]
    (is (= [3] (->> (group/analyze a11y/group parsed)
                    :img-alt-missing
                    (map :row))))))

(deftest cljc-view-failure-falls-back-to-written-source
  (let [err (java.io.StringWriter.)
        parsed (binding [*err* err]
                 (with-redefs [parser/cljs-view (fn [_] (throw (ex-info "boom" {})))]
                   (analyze-source "views.cljc" "#?(:clj [:img]\n   :cljs [:img])" [a11y/group])))]
    (is (= [1 2] (->> (group/analyze a11y/group parsed)
                      :img-alt-missing
                      (map :row)))
        "both branches read, as before the view")
    (is (str/includes? (str err) "could not read the ClojureScript branches of"))))

(deftest cljc-img-is-reported-once
  (let [parsed (analyze-source "views.cljc" "#?(:clj [:img]\n   :cljs [:img])" [a11y/group])
        findings (:img-alt-missing (group/analyze a11y/group parsed))]
    (is (= [2] (map :row findings))
        "only the ClojureScript image is reported at its original line")))

(deftest cljc-subscription-in-each-platform-is-not-duplicate
  (let [parsed (analyze-source "subs.cljc"
                               "(ns app.subs (:require [re-frame.core :refer [reg-sub]]))
#?(:clj (reg-sub :same (fn [_] 1)) :cljs (reg-sub :same (fn [_] 2)))"
                               [re-frame/group])]
    (is (= [:same] (->> parsed
                        :declarations
                        (map :kw)))
        "only one registration reaches cross-file analysis")
    (is (empty? (:duplicate-subs (group/analyze re-frame/group parsed))))))

(deftest cljc-conditional-require-resolves-dispatch-alias
  (let [parsed (analyze-source "views.cljc"
                               "(ns app.views
  (:require #?(:clj [server.events :as e] :cljs [app.events :as e])
            #?@(:cljs [[re-frame.core :as rf]])))
(rf/dispatch [::e/save])"
                               [re-frame/group])]
    (is (= [{:kw :app.events/save
             :type :event
             :file "/work/views.cljc"
             :row 4}]
           (->> parsed
                :usages
                (filter #(= :event (:type %)))))
        "generic namespace reader gets aliases from both conditional require shapes")))

(deftest cljc-language-group-reads-written-branches
  (let [parsed (analyze-source "shared.cljc"
                               "(ns app.shared)
#?(:clj (not (= x y)) :cljs (not (= a b)))
#?(:clj [:img] :cljs [:img])"
                               [idioms/group a11y/group])]
    (is (= 2 (count (:negated-equality (group/analyze idioms/group parsed))))
        "language group still reads both written branches alongside a ClojureScript group")
    (is (= 1 (count (:img-alt-missing (group/analyze a11y/group parsed)))))))

(deftest cljc-language-only-skips-projection
  (with-redefs [parser/cljs-view (fn [_] (throw (ex-info "unexpected projection" {})))]
    (let [parsed (analyze-source "shared.cljc" "(ns shared) #?(:clj (not (= x y)) :cljs (not (= a b)))"
                                 [idioms/group])]
      (is (= 2 (count (:negated-equality (group/analyze idioms/group parsed))))))))

(deftest cljc-views-share-imports-and-positions
  (let [parsed (analyze-source "shared.cljc"
                               "(ns shared (:require [re-frame.core :as rf]))
#?(:clj [:img] :cljs [:img])
#?(:cljs (rf/dispatch [::save]))"
                               [a11y/group re-frame/group idioms/group])]
    (is (= 1 (count (:img-alt-missing (group/analyze a11y/group parsed))))
        "cljs-only group reads selected branch")
    (is (= [{:kw :shared/save
             :type :event
             :file "/work/shared.cljc"
             :row 3}]
           (->> parsed
                :usages
                (filter #(= :event (:type %)))))
        "projected imports and source positions agree across groups")))

(deftest cljc-timed-walks-keep-both-views
  (let [source "(ns shared) #?(:clj (not (= x y)) :cljs (not (= a b))) #?(:clj [:img] :cljs [:img])"
        groups [idioms/group a11y/group]
        ticks (atom 0)
        recorder (timings/recorder (reify LongSupplier (getAsLong [_] (swap! ticks inc))))
        untimed (analyze-source "shared.cljc" source groups)
        timed (analyze-source "shared.cljc" source groups recorder)
        files (:files @(:state recorder))]
    (is (= untimed timed))
    (is (= 2 (count (:negated-equality (group/analyze idioms/group timed)))))
    (is (= 1 (count (:img-alt-missing (group/analyze a11y/group timed)))))
    (is (= 1 (count files))
        "both walks contribute to one file record")
    (is (= #{:idioms :a11y} (-> files first :handlers keys set)))
    (is (every? pos? (-> files first :handlers vals))
        "handlers in each view are timed")
    (is (= 1 (:parse (first files)))
        "parse and projection are recorded once")
    (is (= (+ 2 (* 2 (reduce + (-> files first :handlers vals)))) (:walk (first files)))
        "both walk boundaries and every handler call contribute to walk time")))

(deftest cljc-without-cljs-forms-has-no-ui-findings
  (let [parsed (analyze-source "views.cljc" "#?(:clj [:img])" [a11y/group re-frame/group] (timings/recorder))]
    (is (= {:declarations []
            :usages []
            :dynamic-sites []}
           parsed)
        "empty view still walks safely with whole-file and node handlers")))

(deftest cljs-files-keep-written-source
  (with-redefs [parser/cljs-view (fn [_] (throw (ex-info "unexpected projection" {})))]
    (let [parsed (analyze-source "views.cljs" "#?(:clj [:img] :cljs [:img])" [a11y/group])]
      (is (= 2 (count (:img-alt-missing (group/analyze a11y/group parsed))))))))

(deftest position-reads-node-metadata
  (let [loc (-> (z/of-string "(ns a)\n\n  (f\n   x)") z/right)]
    (is (= [3 3] (parser/position loc))
        "start of form")
    (is (= [[3 3] [4 6]] (parser/position-span loc))
        "start and end of form")
    (is (= 3 (parser/position-row loc))
        "row of form")))

(deftest position-falls-back-without-metadata
  (let [marker-loc (-> (z/of-string "#?(:cljs 1)") z/down)]
    (is (= [0 1] (parser/position marker-loc))
        "fallback for reader conditional marker")
    (is (nil? (parser/position-span marker-loc))
        "no span for reader conditional marker")
    (is (= 0 (parser/position-row marker-loc))
        "row 0 for reader conditional marker")))

(deftest distinct-by-test
  (testing "removes duplicates by key, last one wins"
    (let [result (parser/distinct-by :id [{:id 1
                                           :v :a}
                                          {:id 2
                                           :v :b}
                                          {:id 1
                                           :v :c}])]
      (is (= 2 (count result)))
      (is (= #{1 2} (->> result
                         (map :id)
                         set)))))

  (testing "empty collection returns empty"
    (is (empty? (parser/distinct-by :id []))))

  (testing "no duplicates returns all items"
    (is (= 3 (count (parser/distinct-by :id [{:id 1} {:id 2} {:id 3}]))))))

(deftest macro-alias-keeps-require-alias-of-same-name
  (let [{:keys [results]} (temp-project/run-group re-frame/group
                                                  {"app/events.cljs" "(ns app.events (:require [re-frame.core :as rf]))
(rf/reg-event-db ::save (fn [db _] db))"
                                                   "app/views.cljs" "(ns app.views
  (:require [app.events :as e] [re-frame.core :as rf])
  (:require-macros [app.macros :as e]))
(defn view [] [:button {:on-click #(rf/dispatch [::e/save])}])"})]
    (is (empty? (:phantom-events results))
        "resolves keyword through require alias")
    (is (empty? (:unused-events results))
        "counts dispatch toward event")))

(deftest macro-aliases-and-refers-are-kept-apart
  (let [ns-info (parser/find-ns-info (z/of-string "(ns app.views
  (:require [app.events :as e :refer [save]] [app.ui :refer-macros [panel]])
  (:require-macros [app.macros :as e :refer [save with-let]]))"))]
    (is (= {:aliases {"e" "app.events"}
            :refers {"save" "app.events"}
            :macro-aliases {"e" "app.macros"}
            :macro-refers {"save" "app.macros"
                           "with-let" "app.macros"
                           "panel" "app.ui"}}
           (select-keys ns-info [:aliases :refers :macro-aliases :macro-refers]))
        "keeps require-macros and refer-macros names out of aliases and refers")))

(defn- test-name-around [loc]
  (some-> (parser/enclosing-test-loc loc) parser/test-name-loc parser/sym-name))

(defn- sub-zipper-and-file-locs
  "Return the same string token reached through a sub-zipper of a test's body and through the file."
  []
  (let [inner-vector (-> (z/of-string "(deftest saves [:div [:b \"x\"]])") z/down z/right z/right)]
    [(-> (z/subzip inner-vector) z/down z/right z/down z/right)
     (-> inner-vector z/down z/right z/down z/right)]))

(deftest enclosing-test-loc-reads-a-sub-zipper-before-the-file
  (binding [parser/*file-memo* (java.util.HashMap.)]
    (let [[in-sub in-file] (sub-zipper-and-file-locs)]
      (is (nil? (parser/enclosing-test-loc in-sub))
          "sub-zipper holds no test")
      (is (= "saves" (test-name-around in-file))
          "file still finds its test after the sub-zipper"))))

(deftest enclosing-test-loc-reads-the-file-before-a-sub-zipper
  (binding [parser/*file-memo* (java.util.HashMap.)]
    (let [[in-sub in-file] (sub-zipper-and-file-locs)]
      (is (= "saves" (test-name-around in-file))
          "file finds its test")
      (is (nil? (parser/enclosing-test-loc in-sub))
          "sub-zipper holds no test though the file's answer is kept"))))

(defn- memo-probe
  "Build a group that records, for every vector, the memo in force and whether a style declaration encloses it."
  [seen]
  (reify group/RuleGroup
    (group-id [_] :memo-probe)
    (group-name [_] "Memo probe")
    (analyze [_ _] {})
    (summary-lines [_ _] [])
    (failed? [_ _] false)
    (suggestions [_] {})
    (docs-anchors [_] {})
    (rule->tier [_] {})
    (default-levels [_] {})
    (platforms [_] #{:cljs})
    (file-extensions [_] #{".cljs"})
    (parse-handlers [_]
      {:handle-vector (fn [loc _ file]
                        (swap! seen conj {:file file
                                          :memo parser/*file-memo*
                                          :style-decl? (hiccup/inside-style-decl? loc)})
                        nil)})))

(deftest analyze-file-gives-each-file-own-memo
  (with-open [file-system (memory-fs/unix)]
    (let [styles (memory-fs/path file-system "/work/styles.cljs")
          views (memory-fs/path file-system "/work/views.cljs")
          seen (atom [])
          probe (memo-probe seen)]
      (memory-fs/write! styles "(defclass c [] [:a])")
      (memory-fs/write! views "(defn v [] [:a])")
      (parser/analyze-file styles [probe])
      (parser/analyze-file views [probe])
      (let [[in-styles in-views] (map (fn [file] (filter #(= (str file) (:file %)) @seen)) [styles views])]
        (is (= [[true true] [false false]] (map #(map :style-decl? %) [in-styles in-views]))
            "each file answered from own forms")
        (is (every? some? (map :memo @seen))
            "memo bound while file is read")
        (is (every? #(identical? (:memo (first in-styles)) (:memo %)) in-styles)
            "one memo throughout file")
        (is (not (identical? (:memo (first in-styles)) (:memo (first in-views))))
            "fresh memo per file")
        (is (nil? parser/*file-memo*)
            "memo unbound after file")))))

(defn- file-probe
  "Build a group whose file handler calls `on-file` with the file's path and declares the file."
  [on-file]
  (reify group/RuleGroup
    (group-id [_] :file-probe)
    (group-name [_] "File probe")
    (analyze [_ _] {})
    (summary-lines [_ _] [])
    (failed? [_ _] false)
    (suggestions [_] {})
    (docs-anchors [_] {})
    (rule->tier [_] {})
    (default-levels [_] {})
    (platforms [_] #{:cljs})
    (file-extensions [_] #{".cljs"})
    (parse-handlers [_]
      {:handle-file (fn [_ _ file]
                      (on-file file)
                      {:decls [{:file file
                                :memo parser/*file-memo*
                                :thread (Thread/currentThread)}]
                       :dynamics []
                       :usages []})})))

(defn- text-probe
  "Build a group whose file handler adds the text that the parser read to `texts`."
  [texts]
  (reify group/RuleGroup
    (group-id [_] :text-probe)
    (group-name [_] "Text probe")
    (analyze [_ _] {})
    (summary-lines [_ _] [])
    (failed? [_ _] false)
    (suggestions [_] {})
    (docs-anchors [_] {})
    (rule->tier [_] {})
    (default-levels [_] {})
    (platforms [_] #{:cljs})
    (file-extensions [_] #{".cljs"})
    (parse-handlers [_]
      {:handle-file (fn [zloc _ _]
                      (swap! texts conj (z/root-string zloc))
                      nil)})))

(deftest analyze-file-reads-bytes-that-are-not-utf-8-as-z-of-file-does
  ;; z/of-file opens a file with clojure.java.io, which reads only the real disk.
  (let [dir (temp-dir/create-dir "cljs-patrol")
        file (disk/path dir "a.cljs")
        texts (atom [])]
    (try
      (Files/write file
                   (byte-array (concat (.getBytes "(ns a)\r\n(def x \"" "UTF-8") [0xC3 0x28] (.getBytes "\")\n" "UTF-8")))
                   (make-array OpenOption 0))
      (parser/analyze-file file [(text-probe texts)])
      (is (= [(z/root-string (z/of-file (str file)))] @texts)
          "same text as z/of-file")
      (is (= ["(ns a)\n(def x \"\uFFFD(\")\n"] @texts)
          "U+FFFD for byte C3, and newlines normalized")
      (finally
        (temp-dir/delete-dir! dir)))))

(deftest analyze-project-prints-source-folder-as-typed
  (with-open [file-system (memory-fs/unix)]
    (let [dir (memory-fs/path file-system "/work/src")
          errors (java.io.StringWriter.)]
      (memory-fs/write! (.resolve dir "a.cljs") "(ns a)")
      (binding [*err* errors]
        (parser/analyze-project {:path dir
                                 :text "/work/src//"}
                                [(file-probe (constantly nil))]))
      (is (= "Analyzing 1 files under /work/src// ...\n" (str errors))
          "typed text kept, though Path drops trailing slashes"))))

(deftest analyze-file-gives-reason-for-file-it-cannot-read
  ;; Jimfs does not check file permissions, so this test locks a file on the real disk.
  (let [dir (temp-dir/create-dir "cljs-patrol")
        file (disk/path dir "a.cljs")
        errors (java.io.StringWriter.)]
    (try
      (spit (str file) "(ns a)")
      (disk/with-locked-file
        file
        (fn []
          (binding [*err* errors]
            (is (= {:unreadable "AccessDeniedException"} (parser/analyze-file file [(file-probe (constantly nil))]))
                "file that cannot be read gives reason"))
          (is (= "" (str errors))
              "nothing printed")))
      (finally
        (temp-dir/delete-dir! dir)))))

(defn- with-project
  "Write `sources`, a map of file name to source, to an in-memory folder and call `f` with it and its files in walk order."
  [sources f]
  (with-open [file-system (memory-fs/unix)]
    (let [dir (memory-fs/path file-system "/work/src")]
      (Files/createDirectories dir (make-array FileAttribute 0))
      (doseq [[file-name source] sources]
        (memory-fs/write! (.resolve dir ^String file-name) source))
      (f dir (mapv str (fs/source-paths dir #{".cljs"}))))))

(def ^:private four-files
  {"a.cljs" "(ns a)"
   "b.cljs" "(ns b)"
   "c.cljs" "(ns c)"
   "d.cljs" "(ns d)"})

(defn- analyze-quietly [dir groups jobs]
  (binding [*err* (java.io.StringWriter.)]
    (doall (:declarations (parser/analyze-project (memory-fs/typed dir) groups nil jobs)))))

(deftest parallel-results-keep-file-order
  (with-project four-files
    (fn [dir files]
      (let [finished (atom [])
            probe (file-probe (fn [file]
                                (when (= file (first files))
                                  (Thread/sleep 300))
                                (swap! finished conj file)))
            declarations (analyze-quietly dir [probe] 4)]
        (is (not= (first files) (first @finished))
            "first file finishes after others")
        (is (= files (map :file declarations))
            "results in file order")))))

(deftest parallel-run-submits-every-file-before-awaiting-first
  (let [file-count 40]
    (with-project (into {} (map #(vector (format "f%02d.cljs" %) (str "(ns f" % ")"))) (range file-count))
      (fn [dir files]
        (let [others-done (java.util.concurrent.CountDownLatch. (dec file-count))
              others-awaited (promise)
              probe (file-probe (fn [file]
                                  (if (= file (first files))
                                    (deliver others-awaited (.await others-done 5 java.util.concurrent.TimeUnit/SECONDS))
                                    (.countDown others-done))))]
          (analyze-quietly dir [probe] 4)
          (is (true? @others-awaited)
              "later files read while first file waits"))))))

(deftest empty-project-gives-no-declarations
  (with-project {}
    (fn [dir _]
      (is (empty? (analyze-quietly dir [(file-probe (constantly nil))] 4))))))

(deftest parallel-run-lists-unreadable-files-in-file-order
  (with-project {"a.cljs" "(ns a"
                 "b.cljs" "(ns b"
                 "c.cljs" "(ns c"}
    (fn [dir files]
      (memory-fs/write! (memory-fs/path (.getFileSystem ^Path dir) (first files))
                        (str (apply str (repeat 20000 "(defn f [x] [:div {:a 1} x])\n")) "(ns a"))
      (is (= files
             (->> (binding [*err* (java.io.StringWriter.)]
                    (parser/analyze-project (memory-fs/typed dir) [(file-probe (constantly nil))] nil 3))
                  :unreadable-files
                  (map :file)))))))

(deftest analyze-project-lists-files-it-cannot-read
  (with-project {"a.cljs" "(ns a)"
                 "b.cljs" "(ns b"}
    (fn [dir files]
      (let [{:keys [unreadable-files]} (binding [*err* (java.io.StringWriter.)]
                                         (parser/analyze-project (memory-fs/typed dir)
                                                                 [(file-probe (constantly nil))]
                                                                 nil
                                                                 1))]
        (is (= [(second files)] (map :file unreadable-files))
            "only unreadable file listed")
        (is (string? (:unreadable (first unreadable-files)))
            "reason given")))))

(deftest analyze-project-reads-qualified-symbol-with-numeric-name
  ;; The symbol is written here as code, so the self-check in CI must read it on the release classpath.
  (with-project {"a.cljs" (str "(ns a)\n(def x '" 'test/5 ")")}
    (fn [dir files]
      (let [errors (java.io.StringWriter.)
            declarations (binding [*err* errors]
                           (doall (:declarations (parser/analyze-project (memory-fs/typed dir)
                                                                         [(file-probe (constantly nil))]
                                                                         nil
                                                                         1))))]
        (is (= files (map :file declarations))
            "file read")
        (is (not (str/includes? (str errors) "WARN"))
            "no warning")))))

(deftest parallel-run-rethrows-first-failing-file
  (with-project four-files
    (fn [dir files]
      (let [probe (file-probe (fn [file]
                                (condp = file
                                  (first files) (do (Thread/sleep 300)
                                                    (throw (ex-info "first failed" {:file file})))
                                  (second files) (throw (ex-info "second failed" {:file file}))
                                  nil)))
            thrown (try
                     (analyze-quietly dir [probe] 4)
                     nil
                     (catch Exception e e))]
        (is (instance? clojure.lang.ExceptionInfo thrown)
            "exception thrown by handler, not wrapped")
        (is (= {:file (first files)} (ex-data thrown))
            "first failing file in file order")))))

(defn- live-workers []
  (->> (Thread/getAllStackTraces)
       keys
       (filter #(= "cljs-patrol-worker" (.getName ^Thread %)))))

(defn- await-no-workers []
  (loop [attempts 50]
    (when (and (seq (live-workers)) (pos? attempts))
      (Thread/sleep 20)
      (recur (dec attempts))))
  (live-workers))

(deftest parallel-run-shuts-pool-down
  (with-project four-files
    (fn [dir files]
      (let [daemon (atom [])
            probe (file-probe (fn [file]
                                (swap! daemon conj (.isDaemon (Thread/currentThread)))
                                (when (= file (last files))
                                  (throw (ex-info "failed" {})))))]
        (is (thrown? clojure.lang.ExceptionInfo (analyze-quietly dir [probe] 4)))
        (is (every? true? @daemon)
            "workers are daemon threads")
        (is (empty? (await-no-workers))
            "no worker left after failure")
        (analyze-quietly dir [(file-probe (constantly nil))] 4)
        (is (empty? (await-no-workers))
            "no worker left after success")))))

(defn- count-identities [values]
  (let [identities (java.util.IdentityHashMap.)]
    (doseq [value values]
      (.put identities value true))
    (.size identities)))

(deftest parallel-run-gives-each-file-own-memo
  (with-project four-files
    (fn [dir _]
      (let [caller-memo (java.util.HashMap.)
            declarations (binding [parser/*file-memo* caller-memo]
                           (analyze-quietly dir [(file-probe (constantly nil))] 4))
            memos (map :memo declarations)]
        (is (every? some? memos)
            "memo bound in every task")
        (is (not-any? #(identical? caller-memo %) memos)
            "caller's memo not conveyed")
        (is (= 4 (count-identities memos))
            "fresh memo per file")))))

(deftest one-job-reads-files-on-one-worker
  (with-project four-files
    (fn [dir files]
      (let [caller (Thread/currentThread)
            sequential (analyze-quietly dir [(file-probe (constantly nil))] 1)
            parallel (analyze-quietly dir [(file-probe (constantly nil))] 4)]
        (is (= files (map :file sequential))
            "results in file order")
        (is (= ["cljs-patrol-worker"] (->> sequential
                                           (map #(.getName ^Thread (:thread %)))
                                           distinct))
            "one job reads on worker")
        (is (= 1 (->> sequential (map :thread) distinct count))
            "one job reads on single thread")
        (is (not-any? #(identical? caller (:thread %)) parallel)
            "four jobs leave caller")))))

(defn- call-on-small-stack
  "Call `f` on a thread with a 512 KiB stack, the size a native binary gives a thread it starts, and give back what it returns or throws."
  [f]
  (let [outcome (promise)]
    (doto (Thread. nil
                   #(deliver outcome (try (f) (catch Throwable thrown thrown)))
                   "small-stack-caller"
                   (long (* 512 1024)))
      (.start))
    @outcome))

(def ^:private nesting-depth 2000)

(deftest deep-nesting-reads-alike-at-any-jobs
  (with-project {"deep.cljs" (str "(ns deep (:require [re-frame.core :as rf]))\n"
                                  "(rf/reg-sub ::items (fn [_] "
                                  (str/join (repeat nesting-depth "["))
                                  (str/join (repeat nesting-depth "]"))
                                  "))\n")}
    (fn [dir _]
      (let [declarations-with #(call-on-small-stack (fn [] (analyze-quietly dir [re-frame/group] %)))
            sequential (declarations-with 1)
            parallel (declarations-with 4)]
        (is (sequential? sequential)
            "one job reads deep file without overflow")
        (is (= [:deep/items] (map :kw sequential))
            "subscription found past deep form")
        (is (= sequential parallel)
            "one job and four jobs agree")))))

(deftest file-state-test
  (binding [parser/*file-memo* (java.util.HashMap.)]
    (let [state (parser/file-state ::probe 0)]
      (swap! state inc)
      (is (identical? state (parser/file-state ::probe 0))
          "same atom for same key within file")
      (is (= 1 @(parser/file-state ::probe 0))
          "initial value used once")
      (is (not (identical? state (parser/file-state ::other 0)))
          "own atom per key")
      (binding [parser/*file-memo* (java.util.HashMap.)]
        (is (= 0 @(parser/file-state ::probe 0))
            "next file starts afresh"))))
  (is (not (identical? (parser/file-state ::probe 0) (parser/file-state ::probe 0)))
      "fresh atom per call outside file"))

(deftest reader-conditional-origin-survives-projection
  (let [view (-> "[plain #?(:cljs [nested]) #?@(:cljs [spliced]) after]" z/of-string parser/cljs-view)
        [plain branch spliced after] (parser/written-child-locs view)]
    (is (not (parser/inside-reader-conditional? plain))
        "preceding sibling has no reader wrapper")
    (is (parser/inside-reader-conditional? branch)
        "selected branch retains reader origin")
    (is (parser/inside-reader-conditional? (z/down branch))
        "descendant inherits reader origin")
    (is (parser/inside-reader-conditional? spliced)
        "spliced child retains reader origin")
    (is (not (parser/inside-reader-conditional? after))
        "following sibling has no reader wrapper")))

(deftest reader-conditional-origin-is-visible-without-projection
  (let [view (z/of-string "[#?(:cljs [nested]) plain]")
        [reader plain] (parser/written-child-locs view)
        nested (-> reader parser/reader-conditional-branches first second z/down)]
    (is (parser/inside-reader-conditional? nested)
        "written wrapper encloses descendant")
    (is (not (parser/inside-reader-conditional? plain))
        "written sibling has no reader wrapper")))
