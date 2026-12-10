(ns cljs-patrol.baseline-test
  (:require
   [cljs-patrol.baseline :as baseline]
   [cljs-patrol.core :as core]
   [cljs-patrol.disk :as disk]
   [cljs-patrol.fs :as fs]
   [cljs-patrol.group :as group]
   [cljs-patrol.groups.a11y :as a11y]
   [cljs-patrol.groups.docstrings :as docstrings]
   [cljs-patrol.groups.re-frame :as re-frame]
   [cljs-patrol.groups.reagent :as reagent]
   [cljs-patrol.groups.spade :as spade]
   [cljs-patrol.groups.typography :as typography]
   [cljs-patrol.memory-fs :as memory-fs]
   [cljs-patrol.parser :as parser]
   [cljs-patrol.temp-dir :as temp-dir]
   [clojure.edn :as edn]
   [clojure.string :as str]
   [clojure.test :refer [deftest is testing use-fixtures]]
   [clojure.tools.cli :as cli])
  (:import
   (java.io
    IOException
    StringWriter)
   (java.nio.file
    DirectoryNotEmptyException
    FileSystemException
    Files
    LinkOption
    Path)
   (java.nio.file.attribute
    FileAttribute)))

(use-fixtures :each temp-dir/delete-created)

(deftest issue->identity-test
  (testing "keyword-keyed rules use rule + key"
    (is (= {:rule :unused-subs
            :key :app.subs/users}
           (baseline/issue->identity :unused-subs
                                     {:kw :app.subs/users
                                      :type :sub
                                      :file "src/app/subs.cljs"
                                      :row 10}))
        "unused-subs")
    (is (= {:rule :unused-events
            :key :app.events/init}
           (baseline/issue->identity :unused-events
                                     {:kw :app.events/init
                                      :type :event
                                      :file "src/app/events.cljs"
                                      :row 5}))
        "unused-events")
    (is (= {:rule :phantom-subs
            :key :app.subs/missing}
           (baseline/issue->identity :phantom-subs
                                     {:kw :app.subs/missing
                                      :type :sub
                                      :file "src/app/views.cljs"
                                      :row 20}))
        "phantom-subs")
    (is (= {:rule :phantom-events
            :key :app.events/ghost}
           (baseline/issue->identity :phantom-events
                                     {:kw :app.events/ghost
                                      :type :event
                                      :file "src/app/handlers.cljs"
                                      :row 30}))
        "phantom-events"))

  (testing "duplicate rules use rule + key (file not included)"
    (is (= {:rule :duplicate-subs
            :key :app.subs/users}
           (baseline/issue->identity :duplicate-subs
                                     {:kw :app.subs/users
                                      :type :sub
                                      :file "src/app/subs.cljs"
                                      :row 10}))
        "duplicate-subs")
    (is (= {:rule :duplicate-events
            :key :app.events/init}
           (baseline/issue->identity :duplicate-events
                                     {:kw :app.events/init
                                      :type :event
                                      :file "src/app/events.cljs"
                                      :row 5}))
        "duplicate-events"))

  (testing "var-keyed rules use rule + ns + var"
    (is (= {:rule :unused-styles
            :ns "app.ui"
            :var "container-style"}
           (baseline/issue->identity :unused-styles
                                     {:kw :app.ui/container-style
                                      :type :defclass
                                      :file "src/app/ui.cljs"
                                      :row 8}))
        "unused-styles")
    (is (= {:rule :defattrs-as-data
            :ns "app.ui"
            :var "box-attrs"}
           (baseline/issue->identity :defattrs-as-data
                                     {:kw :app.ui/box-attrs
                                      :type :defattrs
                                      :file "src/app/ui.cljs"
                                      :row 12}))
        "defattrs-as-data")
    (is (= {:rule :defclass-as-sole-attr
            :ns "app.ui"
            :var "btn-class"}
           (baseline/issue->identity :defclass-as-sole-attr
                                     {:kw :app.ui/btn-class
                                      :type :defclass
                                      :file "src/app/ui.cljs"
                                      :row 15}))
        "defclass-as-sole-attr")
    (is (= {:rule :mixed-token-groups
            :ns "app.styles"
            :var "heading"}
           (baseline/issue->identity :mixed-token-groups
                                     {:decl-kw :app.styles/heading
                                      :prefixes #{"action-small" "body-short-small"}
                                      :file "src/app/styles.cljs"
                                      :row 20}))
        "mixed-token-groups uses :decl-kw"))

  (testing "site rules use rule + file + line"
    (is (= {:rule :deprecated-effects
            :effect ":dispatch-n"
            :file "src/app/events.cljs"
            :line 42}
           (baseline/issue->identity :deprecated-effects
                                     {:type :deprecated
                                      :effect ":dispatch-n"
                                      :form ":dispatch-n"
                                      :file "src/app/events.cljs"
                                      :row 42}))
        "deprecated-effects")
    (is (= {:rule :pseudo-in-main-map
            :ns "app.ui"
            :var "menu-item-style"
            :selector ":&:hover"}
           (baseline/issue->identity :pseudo-in-main-map
                                     {:kw :app.ui/menu-item-style
                                      :type :pseudo-in-main-map
                                      :selector ":&:hover"
                                      :form ":app.ui/menu-item-style :&:hover"
                                      :file "src/app/ui.cljs"
                                      :row 12}))
        "pseudo-in-main-map identifies by ns + var + selector")
    (is (= {:rule :pseudo-in-main-map
            :ns "app.ui"
            :var "menu-item-style"
            :selector ":&:focus"
            :block ":.icon"}
           (baseline/issue->identity :pseudo-in-main-map
                                     {:kw :app.ui/menu-item-style
                                      :type :pseudo-in-main-map
                                      :selector ":&:focus"
                                      :block ":.icon"
                                      :form ":app.ui/menu-item-style :.icon :&:focus"
                                      :file "src/app/ui.cljs"
                                      :row 14}))
        "a finding in a nested block adds the selector path above it")
    (is (= {:rule :pseudo-in-main-map
            :ns "app.ui"
            :var "menu-item-style"
            :selector ":&:hover"}
           (baseline/issue->identity :pseudo-in-main-map
                                     {:kw :app.ui/menu-item-style
                                      :type :pseudo-in-main-map
                                      :selector ":&:hover"
                                      :block ""
                                      :form ":app.ui/menu-item-style :&:hover"
                                      :file "src/app/ui.cljs"
                                      :row 12}))
        "a base-map finding carries no path, so identities recorded before nesting still match")
    (is (= {:rule :consecutive-self-selectors
            :ns "app.ui"
            :var "badge-marker-attrs"
            :selectors ":&:before,:&:after"}
           (baseline/issue->identity :consecutive-self-selectors
                                     {:kw :app.ui/badge-marker-attrs
                                      :type :consecutive-self-selectors
                                      :selectors [":&:before" ":&:after"]
                                      :form ":app.ui/badge-marker-attrs [:&:before :&:after]"
                                      :file "src/app/ui.cljs"
                                      :row 20}))
        "consecutive-self-selectors identifies by ns + var + joined selectors")
    (is (= {:rule :spade-ampersand-not-at-start
            :ns "app.ui"
            :var "focus-within-style"
            :selector "li:focus-within &"}
           (baseline/issue->identity :spade-ampersand-not-at-start
                                     {:kw :app.ui/focus-within-style
                                      :type :spade-ampersand-not-at-start
                                      :selector "li:focus-within &"
                                      :form ":app.ui/focus-within-style \"li:focus-within &\""
                                      :file "src/app/ui.cljs"
                                      :row 24}))
        "spade-ampersand-not-at-start identifies by ns + var + selector")
    (is (= {:rule :spade-keyword-combinator-selector
            :ns "app.ui"
            :var "child-combinator-style"
            :selectors ":>,:span"}
           (baseline/issue->identity :spade-keyword-combinator-selector
                                     {:kw :app.ui/child-combinator-style
                                      :type :spade-keyword-combinator-selector
                                      :selectors [":>" ":span"]
                                      :form ":app.ui/child-combinator-style [:> :span]"
                                      :file "src/app/ui.cljs"
                                      :row 30}))
        "spade-keyword-combinator-selector identifies by ns + var + joined selectors")
    (is (= {:rule :dynamic-sites
            :form "(rf/dispatch [ev])"
            :file "src/app/handlers.cljs"
            :line 55}
           (baseline/issue->identity :dynamic-sites
                                     {:form "(rf/dispatch [ev])"
                                      :file "src/app/handlers.cljs"
                                      :row 55}))
        "dynamic-sites")
    (is (= {:rule :dynamic-sites
            :form "(dispatch [on-change {:tab tab :sort sort}])"
            :file "src/views.cljs"
            :line 10}
           (baseline/issue->identity :dynamic-sites
                                     {:form "(dispatch [on-change {:tab tab\n                            :sort sort}])"
                                      :file "src/views.cljs"
                                      :row 10}))
        "multiline form collapses to single line")
    (is (= {:rule :img-alt-missing
            :tag :img
            :file "src/views.cljs"
            :form "[:img {:src \"/a.png\"}]"}
           (baseline/issue->identity :img-alt-missing
                                     {:type :img-alt-missing
                                      :kw :img
                                      :form "[:img {:src \"/a.png\"}]"
                                      :file "src/views.cljs"
                                      :row 12
                                      :col 5}))
        "img-alt-missing keyed by tag + file + form; line/col recorded but not in identity")
    (let [same-form (fn [row col]
                      (baseline/issue->identity :img-alt-missing
                                                {:kw :img
                                                 :form "[:img {:src \"/a.png\"}]"
                                                 :file "views.cljs"
                                                 :row row
                                                 :col col}))]
      (is (= (same-form 12 5) (same-form 30 5))
          "identity survives line shifts from reformatting")
      (is (= (same-form 12 5) (same-form 12 30))
          "identity survives column shifts from reformatting"))
    (let [form-a (baseline/issue->identity :img-alt-missing
                                           {:kw :img
                                            :form "[:img {:src \"/a.png\"}]"
                                            :file "views.cljs"
                                            :row 12
                                            :col 5})
          form-b (baseline/issue->identity :img-alt-missing
                                           {:kw :img
                                            :form "[:img {:src \"/b.png\"}]"
                                            :file "views.cljs"
                                            :row 12
                                            :col 5})]
      (is (not= form-a form-b)
          "distinct form snippets get distinct identities"))
    (is (= {:rule :missing-accessible-name
            :tag :textarea
            :file "src/views.cljs"
            :form "[:textarea {:placeholder \"…\"}]"}
           (baseline/issue->identity :missing-accessible-name
                                     {:type :missing-accessible-name
                                      :kw :textarea
                                      :form "[:textarea {:placeholder \"…\"}]"
                                      :file "src/views.cljs"
                                      :row 42
                                      :col 3}))
        "missing-accessible-name keyed by tag + file + form")
    (is (= {:rule :redundant-into-hiccup
            :tag :ul
            :file "src/views.cljs"
            :form "(into [:ul] (for [x xs] [:li x]))"}
           (baseline/issue->identity :redundant-into-hiccup
                                     {:type :redundant-into-hiccup
                                      :kw :ul
                                      :form "(into [:ul] (for [x xs] [:li x]))"
                                      :file "src/views.cljs"
                                      :row 12
                                      :col 3}))
        "redundant-into-hiccup keyed by tag + file + form")
    (is (= {:rule :empty-fragment-props
            :tag :<>
            :file "src/views.cljs"
            :form "[:<> {} [row]]"}
           (baseline/issue->identity :empty-fragment-props
                                     {:type :empty-fragment-props
                                      :kw :<>
                                      :form "[:<> {} [row]]"
                                      :file "src/views.cljs"
                                      :row 12
                                      :col 3}))
        "empty-fragment-props keyed by tag + file + form")
    (is (= {:rule :redundant-fragment
            :tag :<>
            :file "src/views.cljs"
            :form "[:<> [row]]"}
           (baseline/issue->identity :redundant-fragment
                                     {:type :redundant-fragment
                                      :kw :<>
                                      :form "[:<> [row]]"
                                      :file "src/views.cljs"
                                      :row 12
                                      :col 3}))
        "redundant-fragment keyed by tag + file + form")
    (is (= {:rule :inline-component
            :kind 'actions
            :file "src/views.cljs"
            :form "[:div [button {:on-click save} \"Save\"] [button {:on-click cancel} \"Cancel\"]]"}
           (baseline/issue->identity :inline-component
                                     {:type :inline-component
                                      :kw 'actions
                                      :form "[:div [button {:on-click save} \"Save\"] [button {:on-click cancel} \"Cancel\"]]"
                                      :file "src/views.cljs"
                                      :row 12
                                      :col 3}))
        "inline-component keyed by binding + file + form")
    (let [wrapper "[:button {:on-click f :class \"post-card post-card--open\"} [:div {:cla..."
          identity-of (fn [inner-form row]
                        (baseline/issue->identity :nested-interactive-element
                                                  {:type :nested-interactive-element
                                                   :kw :button
                                                   :form wrapper
                                                   :inner-form inner-form
                                                   :hint (str "on line " row)
                                                   :file "src/views.cljs"
                                                   :row 12
                                                   :col 3}))]
      (is (= {:rule :nested-interactive-element
              :tag :button
              :file "src/views.cljs"
              :form wrapper
              :inner-form "[:a {:href url} \"Share\"]"}
             (identity-of "[:a {:href url} \"Share\"]" 18))
          "a container rule adds the inner element's snippet, and never the hint")
      (is (not= (identity-of "[:a {:href url} \"Share\"]" 18)
                (identity-of "[:button {:on-click remove!} \"Remove\"]" 24))
          "two findings on wrappers truncating alike stay apart")
      (is (= (identity-of "[:a {:href url} \"Share\"]" 18)
             (identity-of "[:a {:href url} \"Share\"]" 94))
          "the same finding keeps its identity when the code above it moves")))

  (testing "unknown rule throws"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Unknown rule"
                          (baseline/issue->identity :bogus-rule {:kw :foo}))))

  (testing "ignores volatile fields"
    (let [id1 (baseline/issue->identity :unused-subs
                                        {:kw :app/foo
                                         :type :sub
                                         :file "a.cljs"
                                         :row 1})
          id2 (baseline/issue->identity :unused-subs
                                        {:kw :app/foo
                                         :type :sub
                                         :file "a.cljs"
                                         :row 99})]
      (is (= id1 id2)
          "line number change"))
    (let [id1 (baseline/issue->identity :unused-subs
                                        {:kw :app/foo
                                         :type :sub
                                         :file "old.cljs"
                                         :row 1})
          id2 (baseline/issue->identity :unused-subs
                                        {:kw :app/foo
                                         :type :sub
                                         :file "new.cljs"
                                         :row 1})]
      (is (= id1 id2)
          "file change")))

  (testing "relativizes file paths against source-dir"
    (let [id (baseline/issue->identity :deprecated-effects
                                       {:type :deprecated
                                        :effect ":dispatch-n"
                                        :form ":dispatch-n"
                                        :file "/projects/myapp/src/events.cljs"
                                        :row 42}
                                       (disk/path "/projects/myapp"))]
      (is (= "src/events.cljs" (:file id))
          "absolute path becomes relative to source-dir"))
    (let [id (baseline/issue->identity :deprecated-effects
                                       {:type :deprecated
                                        :effect ":dispatch-n"
                                        :form ":dispatch-n"
                                        :file "src/events.cljs"
                                        :row 42})]
      (is (= "src/events.cljs" (:file id))
          "relative path without source-dir stays unchanged"))
    (let [id (baseline/issue->identity :deprecated-effects
                                       {:type :deprecated
                                        :effect ":dispatch-n"
                                        :form ":dispatch-n"
                                        :file "/other/project/src/events.cljs"
                                        :row 42}
                                       (disk/path "/projects/myapp"))]
      (is (= "/other/project/src/events.cljs" (:file id))
          "path outside source-dir stays unchanged"))
    (let [id (baseline/issue->identity :deprecated-effects
                                       {:type :deprecated
                                        :effect ":dispatch-n"
                                        :form ":dispatch-n"
                                        :file "src/events.cljs"
                                        :row 42}
                                       (disk/path "src/events.cljs"))]
      (is (= "" (:file id))
          "path that is source-dir becomes empty, as a run on one file gives"))
    (let [id (baseline/issue->identity :deprecated-effects
                                       {:type :deprecated
                                        :effect ":dispatch-n"
                                        :form ":dispatch-n"
                                        :file "src/events.cljs"
                                        :row 42}
                                       (disk/path "src"))]
      (is (= "events.cljs" (:file id))
          "relative path becomes relative to relative source-dir"))))

(deftest issue->identity-keeps-windows-separator-in-file-key
  (with-open [file-system (memory-fs/windows)]
    (is (= "src\\x\\events.cljs"
           (:file (baseline/issue->identity :deprecated-effects
                                            {:type :deprecated
                                             :effect ":dispatch-n"
                                             :form ":dispatch-n"
                                             :file "C:\\work\\src\\x\\events.cljs"
                                             :row 42}
                                            (memory-fs/path file-system "C:\\work"))))
        "key relative to source dir keeps separator of Windows")))

(deftest result->identities-test
  (let [result {:unused-subs [{:kw :app/a
                               :type :sub
                               :file "a.cljs"
                               :row 1}
                              {:kw :app/b
                               :type :sub
                               :file "b.cljs"
                               :row 2}]
                :phantom-events [{:kw :app/c
                                  :type :event
                                  :file "c.cljs"
                                  :row 3}]
                :dynamic-sites [{:form "(rf/dispatch [x])"
                                 :file "d.cljs"
                                 :row 4}]}]
    (is (= #{{:rule :unused-subs
              :key :app/a}
             {:rule :unused-subs
              :key :app/b}
             {:rule :phantom-events
              :key :app/c}
             {:rule :dynamic-sites
              :form "(rf/dispatch [x])"
              :file "d.cljs"
              :line 4}}
           (baseline/result->identities result))))
  (is (= #{} (baseline/result->identities {:unused-subs []
                                           :phantom-events []}))
      "empty result returns empty set"))

(def ^:private test-issues
  #{{:rule :unused-subs
     :key :app/b}
    {:rule :unused-subs
     :key :app/a}
    {:rule :unused-styles
     :ns "app.ui"
     :var "z-style"}
    {:rule :unused-styles
     :ns "app.ui"
     :var "a-style"}})

(deftest write-baseline-test
  (testing "round-trip preserves issue set"
    (memory-fs/with-baseline-path
      (fn [path]
        (baseline/write-baseline path test-issues)
        (let [{:keys [ok]} (baseline/read-baseline (memory-fs/typed path))]
          (is (= test-issues ok))))))

  (testing "deterministic sort order"
    (memory-fs/with-baseline-path
      (fn [path]
        (baseline/write-baseline path test-issues)
        (let [data (edn/read-string (memory-fs/read-text path))
              rules (->> data
                         :issues
                         (mapv :rule))]
          (is (= rules (sort-by str rules)))))))

  (testing "includes metadata"
    (memory-fs/with-baseline-path
      (fn [path]
        (baseline/write-baseline path test-issues)
        (let [data (edn/read-string (memory-fs/read-text path))]
          (is (= baseline/baseline-version (:version data)))
          (is (string? (:generated-at data)))
          (is (string? (:tool-version data)))
          (is (seq (:tool-version data))
              "tool-version is never blank")))))

  (testing "tool-version falls back to \"dev\" when no VERSION resource is present"
    (memory-fs/with-baseline-path
      (fn [path]
        (baseline/write-baseline path test-issues)
        (let [data (edn/read-string (memory-fs/read-text path))]
          (is (= "dev" (:tool-version data))
              "test classpath has no cljs_patrol/VERSION resource")))))

  (testing "creates parent directories"
    (memory-fs/with-baseline-path
      (fn [^Path file]
        (let [path (.resolveSibling file "missing/sub/baseline.edn")]
          (baseline/write-baseline path test-issues)
          (is (Files/isRegularFile path (make-array LinkOption 0)))))))

  (testing "summary counts totals and rule->total (sorted, deterministic)"
    (memory-fs/with-baseline-path
      (fn [path]
        (baseline/write-baseline path test-issues)
        (let [data (edn/read-string (memory-fs/read-text path))
              summary (:summary data)]
          (is (= 4 (:total summary)))
          (is (= {:unused-styles 2
                  :unused-subs 2}
                 (:rule->total summary)))
          (is (= [:unused-styles :unused-subs]
                 (-> summary :rule->total keys vec))
              "rule->total keys are sorted alphabetically")
          (is (= {:bugs 0
                  :deprecations 0
                  :cleanup 0}
                 (:tier->total summary))
              "without rule->tier, all tiers are zero")
          (is (= [:bugs :deprecations :cleanup]
                 (-> summary :tier->total keys vec))
              "tier->total keys follow canonical order: bugs, deprecations, cleanup")))))

  (testing "summary tier->total is populated when rule->tier is provided"
    (memory-fs/with-baseline-path
      (fn [path]
        (let [rule->tier {:unused-subs :cleanup
                          :unused-styles :cleanup}]
          (baseline/write-baseline path test-issues rule->tier)
          (let [data (edn/read-string (memory-fs/read-text path))
                summary (:summary data)]
            (is (= {:bugs 0
                    :deprecations 0
                    :cleanup 4}
                   (:tier->total summary))))))))

  (testing "summary handles empty issue set"
    (memory-fs/with-baseline-path
      (fn [path]
        (baseline/write-baseline path #{})
        (let [data (edn/read-string (memory-fs/read-text path))
              summary (:summary data)]
          (is (= 0 (:total summary)))
          (is (= {} (:rule->total summary)))
          (is (= {:bugs 0
                  :deprecations 0
                  :cleanup 0}
                 (:tier->total summary))))))))

(defn- sibling-temp-files [^Path path]
  (let [prefix (str (.getFileName path))]
    (with-open [siblings (Files/list (.getParent path))]
      (->> (iterator-seq (.iterator siblings))
           (map (fn [^Path p] (str (.getFileName p))))
           (filter #(and (str/starts-with? % prefix) (str/ends-with? % ".tmp")))
           sort
           vec))))

(defn- fail-mid-write [_ _]
  (throw (RuntimeException. "boom mid-write")))

(deftest write-baseline-atomicity-test
  (testing "a failure partway through leaves the existing baseline intact"
    (memory-fs/with-baseline-path
      (fn [path]
        (baseline/write-baseline path test-issues)
        (let [original (memory-fs/read-text path)]
          (is (thrown? RuntimeException
                       (with-redefs-fn {#'baseline/write-summary fail-mid-write}
                         (fn [] (baseline/write-baseline path #{}))))
              "the write failure still propagates")
          (is (= original (memory-fs/read-text path))
              "existing baseline is byte-for-byte unchanged")
          (is (= test-issues (-> path memory-fs/typed baseline/read-baseline :ok))
              "surviving baseline is still readable")))))

  (testing "no temp file is left behind"
    (memory-fs/with-baseline-path
      (fn [path]
        (baseline/write-baseline path test-issues)
        (is (= [] (sibling-temp-files path))
            "after a successful write")
        (with-redefs-fn {#'baseline/write-summary fail-mid-write}
          (fn [] (is (thrown? RuntimeException (baseline/write-baseline path #{}))
                     "the write failure still propagates")))
        (is (= [] (sibling-temp-files path))
            "after a failed write"))))

  (testing "the temp file sits next to the target, which is what lets the move be atomic"
    (memory-fs/with-baseline-path
      (fn [path]
        (let [in-flight (atom nil)]
          (baseline/write-baseline path test-issues)
          (with-redefs-fn {#'baseline/write-summary
                           (fn [w summary]
                             (reset! in-flight (sibling-temp-files path))
                             (fail-mid-write w summary))}
            (fn [] (is (thrown? RuntimeException (baseline/write-baseline path #{}))
                       "the write failure still propagates")))
          (is (= 1 (count @in-flight))
              "a temp file exists beside the target while the write is in flight"))))))

(deftest write-baseline-keeps-write-failure-when-temp-file-stays-test
  (memory-fs/with-baseline-path
    (fn [^Path path]
      (let [temp-path (.resolveSibling path (str (.getFileName path) ".7.tmp"))
            _ (Files/createDirectories (.resolve temp-path "held") (make-array FileAttribute 0))
            err (StringWriter.)
            thrown (binding [*err* err]
                     (with-redefs [fs/nano-time (constantly 7)]
                       (try
                         (baseline/write-baseline path test-issues)
                         nil
                         (catch IOException e
                           e))))]
        (is (some? thrown)
            "write into folder throws")
        (is (not (instance? DirectoryNotEmptyException thrown))
            "failed delete of temp file does not replace write failure")
        (is (str/includes? (str err) (str "WARN: could not delete " temp-path ": DirectoryNotEmptyException\n"))
            "failed delete is warned about on stderr")))))

(deftest write-baseline-throws-when-parent-is-file-test
  (memory-fs/with-baseline-path
    (fn [^Path path]
      (memory-fs/write! path "")
      (is (thrown? FileSystemException (baseline/write-baseline (.resolve path "baseline.edn") test-issues))
          "parent that is a file cannot hold baseline"))))

(deftest read-baseline-names-file-as-typed
  (memory-fs/with-baseline-path
    (fn [path]
      (let [baseline {:path path
                      :text "./ci//baseline.edn"}
            error-of (fn [content]
                       (memory-fs/write! path content)
                       (:error (baseline/read-baseline baseline)))]
        (is (str/starts-with? (error-of "[1 2 3]") "Malformed baseline file: ./ci//baseline.edn ")
            "malformed file named as typed")
        (is (str/starts-with? (error-of "{:version 999}") "Baseline version mismatch in ./ci//baseline.edn: ")
            "version mismatch named as typed")
        (is (str/starts-with? (error-of "{:version") "Failed to parse baseline file: ./ci//baseline.edn\n")
            "parse error named as typed")
        (is (str/starts-with? (:error (baseline/read-baseline {:path nil
                                                               :text ""}))
                              "Baseline file not found: \n")
            "path that names no file is not found")))))

(deftest read-baseline-of-unreadable-file-names-typed-path-and-asks-for-read-access
  (let [path (temp-dir/file-path "baseline.edn")]
    (spit path "{:version 4 :issues []}")
    (disk/with-locked-file
      (disk/path path)
      (fn []
        (is (= {:error (str "Cannot read baseline file ./ci//baseline.edn: AccessDeniedException"
                            "\nGive the tool read access to the file, then run it again.")}
               (baseline/read-baseline {:path (disk/path path)
                                        :text "./ci//baseline.edn"}))
            "typed text and exception class, not path in message")))))

(def ^:private old-bang-binding
  {:rule :bang-prefixed-binding
   :file "views.cljs"
   :test "panel"
   :kind '!open
   :form "(let [!open (atom false)] [:div @!open])"})

(def ^:private short-bang-binding
  (assoc old-bang-binding :form "!open (atom false)"))

(defn- write-old-bang-baseline [path issues]
  (memory-fs/write! path (pr-str {:version baseline/baseline-version
                                  :tool-version "0.0.67"
                                  :issues issues})))

(deftest bang-binding-old-baseline-matches-after-body-edit
  (memory-fs/with-baseline-path
    (fn [path]
      (write-old-bang-baseline path #{old-bang-binding})
      (let [old (-> path memory-fs/typed baseline/read-baseline :ok)]
        (is (= {:new #{}
                :present #{short-bang-binding}
                :fixed #{}}
               (baseline/diff-baseline old #{short-bang-binding}))
            "whole-form entry matches current binding without new or fixed findings")))))

(deftest bang-binding-old-baseline-rewrites-short
  (memory-fs/with-baseline-path
    (fn [path]
      (write-old-bang-baseline path #{old-bang-binding})
      (is (= {:added #{}} (baseline/find-added-identities (memory-fs/typed path) #{short-bang-binding}))
          "migration passes baseline write guard without allow-new")
      (baseline/write-baseline path #{short-bang-binding})
      (is (= #{short-bang-binding} (-> path memory-fs/typed baseline/read-baseline :ok))
          "next write replaces whole form with binding pair"))))

(deftest bang-binding-old-baseline-matches-one-current-binding
  (let [other (assoc short-bang-binding :form "!open (atom true)")
        expected {:new #{other}
                  :present #{short-bang-binding}
                  :fixed #{}}]
    (is (= expected (baseline/diff-baseline #{old-bang-binding} #{short-bang-binding other}))
        "one old entry matches lexically first current form with shared keys")
    (is (= expected (baseline/diff-baseline #{old-bang-binding} (set [other short-bang-binding])))
        "input order leaves ambiguous match unchanged")))

(deftest bang-binding-old-baseline-matches-two-current-bindings
  (let [other-old (assoc old-bang-binding :form "(let [!open (atom true)] @!open)")
        current #{short-bang-binding (assoc short-bang-binding :form "!open (atom true)")}]
    (is (= {:new #{}
            :present current
            :fixed #{}}
           (baseline/diff-baseline #{old-bang-binding other-old} current))
        "two old entries cover two bindings sharing migration keys")))

(deftest bang-binding-migration-expands-one-whole-form
  (let [old (assoc old-bang-binding :kind '!x :form "(let [!x 1 !x 2] !x)")
        first-binding (assoc old :form "!x 1")
        second-binding (assoc old :form "!x 2")
        current #{first-binding second-binding}]
    (is (= {:new #{}
            :present current
            :fixed #{}}
           (baseline/diff-baseline #{old} current))
        "one legacy identity covers distinct bindings in its written form")
    (let [added (assoc old :form "!x 0")]
      (is (= {:new #{added}
              :present current
              :fixed #{}}
             (baseline/diff-baseline #{old} (conj current added)))
          "unchanged bindings take priority over lexically earlier additions"))
    (is (= {:new #{}
            :present #{first-binding}
            :fixed #{old}}
           (baseline/diff-baseline #{old} #{first-binding}))
        "removing one of two distinct bindings reports a real fix")))

(deftest bang-binding-migration-collapses-two-whole-forms
  (let [old (assoc old-bang-binding :kind '!x :form "(let [!x 1] !x)")
        other (assoc old :form "(let [!x 1] (+ !x 1))")
        current (assoc old :form "!x 1")]
    (is (= {:new #{}
            :present #{current}
            :fixed #{}}
           (baseline/diff-baseline #{old other} #{current}))
        "two legacy entries representing one current identity produce no false fix")
    (let [added (assoc current :form "!x 2")]
      (is (= {:new #{added}
              :present #{current}
              :fixed #{}}
             (baseline/diff-baseline #{old other} #{current added}))
          "duplicate legacy coverage cannot hide a new binding"))
    (is (= {:new #{}
            :present #{}
            :fixed #{old other}}
           (baseline/diff-baseline #{old other} #{}))
        "removing all bindings fixes both legacy entries")))

(deftest bang-binding-old-baseline-keeps-unmatched-entry-fixed
  (let [other-old (assoc old-bang-binding :form "(let [!open (atom true)] @!open)")]
    (is (= {:new #{}
            :present #{short-bang-binding}
            :fixed #{other-old}}
           (baseline/diff-baseline #{old-bang-binding other-old} #{short-bang-binding}))
        "old form text order chooses which excess entry stays fixed")))

(deftest bang-binding-migration-reserves-exact-matches
  (let [other (assoc short-bang-binding :form "!open (atom true)")
        current #{short-bang-binding other}]
    (is (= {:new #{}
            :present current
            :fixed #{}}
           (baseline/diff-baseline #{old-bang-binding short-bang-binding} current))
        "exact short match cannot consume whole-form migration slot")))

(deftest bang-binding-migration-requires-all-binding-keys
  (doseq [[key value] [[:rule :negated-test] [:file "other.cljs"] [:test "other-panel"] [:kind '!ready]]]
    (let [other (assoc short-bang-binding key value)]
      (is (= {:new #{other}
              :present #{}
              :fixed #{old-bang-binding}}
             (baseline/diff-baseline #{old-bang-binding} #{other}))
          (str "migration requires matching " (name key))))))

(deftest bang-binding-short-baseline-requires-initializer
  (let [other (assoc short-bang-binding :form "!open (atom true)")]
    (is (= {:new #{other}
            :present #{}
            :fixed #{short-bang-binding}}
           (baseline/diff-baseline #{short-bang-binding} #{other}))
        "short entries never use loose migration matching")))

(deftest bang-binding-migration-leaves-other-rules-exact
  (let [old (assoc old-bang-binding :rule :negated-test)
        current (assoc short-bang-binding :rule :negated-test)]
    (is (= {:new #{current}
            :present #{}
            :fixed #{old}}
           (baseline/diff-baseline #{old} #{current}))
        "whole forms of other rules receive no migration")))

(deftest find-added-identities-throws-on-nil-path
  (is (thrown? NullPointerException (baseline/find-added-identities {:path nil
                                                                     :text ""}
                                                                    #{}))))

(deftest collect-identities-throws-on-nil-source-dir
  (is (thrown? NullPointerException (baseline/collect-identities [{:source-dir nil
                                                                   :group-results [{:deprecated-effects []}]}]))))

(deftest write-baseline-writes-lone-surrogate-as-question-mark
  (memory-fs/with-baseline-path
    (fn [path]
      (baseline/write-baseline path #{{:rule :commented-out-code
                                       :kind 'x
                                       :file "a.cljs"
                                       :form "x\uD83D"}})
      (is (str/includes? (memory-fs/read-text path) ":form \"x?\"}]}\n")
          "lone surrogate written as ?, as clojure.java.io/writer writes it"))))

(deftest read-baseline-test
  (testing "missing file"
    (memory-fs/with-baseline-path
      (fn [path]
        (let [{:keys [error]} (baseline/read-baseline (memory-fs/typed path))]
          (is (some? error))
          (is (re-find #"--baseline-write" error)
              "hints to run --baseline-write")))))

  (testing "version mismatch"
    (memory-fs/with-baseline-path
      (fn [path]
        (memory-fs/write! path (pr-str {:version 999
                                        :issues []}))
        (let [{:keys [error]} (baseline/read-baseline (memory-fs/typed path))]
          (is (some? error))
          (is (re-find #"version" error))))))

  (testing "malformed data"
    (memory-fs/with-baseline-path
      (fn [path]
        (memory-fs/write! path "[1 2 3]")
        (let [{:keys [error]} (baseline/read-baseline (memory-fs/typed path))]
          (is (some? error))))))

  (testing "unparseable EDN"
    (memory-fs/with-baseline-path
      (fn [path]
        (memory-fs/write! path "{:version 1 :issues [unclosed")
        (let [{:keys [error]} (baseline/read-baseline (memory-fs/typed path))]
          (is (some? error)
              "returns error instead of throwing"))))))

(def ^:private id-a {:rule :unused-subs
                     :key :app/a})
(def ^:private id-b {:rule :unused-subs
                     :key :app/b})
(def ^:private id-c {:rule :unused-subs
                     :key :app/c})

(deftest diff-baseline-test
  (is (= {:new #{id-a id-b}
          :present #{}
          :fixed #{}}
         (baseline/diff-baseline #{} #{id-a id-b}))
      "all new")
  (is (= {:new #{}
          :present #{id-a id-b}
          :fixed #{}}
         (baseline/diff-baseline #{id-a id-b} #{id-a id-b}))
      "all present")
  (is (= {:new #{}
          :present #{}
          :fixed #{id-a id-b}}
         (baseline/diff-baseline #{id-a id-b} #{}))
      "all fixed")
  (is (= {:new #{id-c}
          :present #{id-a}
          :fixed #{id-b}}
         (baseline/diff-baseline #{id-a id-b} #{id-a id-c}))
      "mixed")
  (is (= {:new #{}
          :present #{}
          :fixed #{}}
         (baseline/diff-baseline #{} #{}))
      "both empty"))

(deftest find-added-identities-test
  (memory-fs/with-baseline-path
    (fn [path]
      (let [baseline (memory-fs/typed path)]
        (is (= {:added #{}}
               (baseline/find-added-identities baseline #{id-a}))
            "nothing to compare before first write")
        (baseline/write-baseline path #{id-a id-b})
        (is (= {:added #{}}
               (baseline/find-added-identities baseline #{id-a id-b}))
            "same findings add nothing")
        (is (= {:added #{}}
               (baseline/find-added-identities baseline #{id-a}))
            "fixed findings add nothing")
        (is (= {:added #{id-c}}
               (baseline/find-added-identities baseline #{id-a id-c}))
            "finding missing from baseline is added")
        (memory-fs/write! path (pr-str {:version 999
                                        :issues []}))
        (is (re-find #"version"
                     (:error (baseline/find-added-identities baseline #{id-a})))
            "unreadable baseline reports its error")))))

(deftest collect-identities-test
  (let [run-results [{:source-dir (disk/path "src")
                      :group-results [{:unused-subs [{:kw :app/a
                                                      :type :sub
                                                      :file "a.cljs"
                                                      :row 1}]
                                       :phantom-events []}
                                      {:unused-styles [{:kw :app.ui/s
                                                        :type :defclass
                                                        :file "s.cljs"
                                                        :row 2}]}]}]
        ids (baseline/collect-identities run-results)]
    (is (= #{{:rule :unused-subs
              :key :app/a}
             {:rule :unused-styles
              :ns "app.ui"
              :var "s"}}
           ids))))

(deftest collect-identities-when-empty-test
  (let [run-results [{:source-dir (disk/path "src")
                      :group-results [{:unused-subs []
                                       :phantom-events []}
                                      {:unused-styles []}]}]]
    (is (= #{} (baseline/collect-identities run-results)))))

(defn- with-config-path
  "Call `f` with the `Path` of a config file that does not exist yet, on a new in-memory file system."
  [f]
  (with-open [file-system (memory-fs/unix)]
    (f (memory-fs/path file-system "/work/.cljs-patrol/config.edn"))))

(deftest read-config-test
  (testing "malformed config surfaces a stderr warning and returns {}"
    (with-config-path
      (fn [path]
        (memory-fs/write! path "{:unclosed")
        (let [err (StringWriter.)]
          (binding [*err* err]
            (is (= {} (baseline/read-config path))))
          (is (str/includes? (str err) (str "could not parse " path ": "))
              "warning names config file on stderr")))))

  (testing "valid config parses through"
    (with-config-path
      (fn [path]
        (memory-fs/write! path "{:foo 1}")
        (is (= {:foo 1} (baseline/read-config path))))))

  (testing "missing config gives empty map"
    (with-config-path
      (fn [path]
        (is (= {} (baseline/read-config path)))))))

(def ^:private defaults
  {:baseline-path nil
   :strict-baseline false
   :quiet-baseline false})

(deftest merge-config-test
  (is (= (assoc defaults :strict-baseline true)
         (baseline/merge-config {:baseline {:strict true}} {}))
      "config sets strict")
  (is (= (assoc defaults :quiet-baseline true)
         (baseline/merge-config {:baseline {:quiet true}} {}))
      "config sets quiet")
  (is (= (assoc defaults :baseline-path "custom/path.edn")
         (baseline/merge-config {:baseline {:path "custom/path.edn"}} {}))
      "config sets path")
  (is (= defaults
         (baseline/merge-config {} {}))
      "empty config and empty cli yields all defaults")
  (is (= (assoc (assoc defaults :baseline-path "cli.edn") :strict-baseline true)
         (baseline/merge-config {:baseline {:path "config.edn"
                                            :strict true}}
                                {:baseline-path "cli.edn"}))
      "cli path overrides config path"))

(deftest disabled-rules-config-key
  (with-open [file-system (memory-fs/unix)]
    (let [path (memory-fs/path file-system "/work/.cljs-patrol/config.edn")]
      (memory-fs/write! path "{:disabled-rules #{:unused-styles}}")
      (let [opts (baseline/merge-config (baseline/read-config path) {})
            run-results [{:source-dir :source
                          :group-results [{:unused-styles [{:kw :styles/unused}]
                                           :pseudo-in-main-map [{:kw :styles/broken}]}]}]]
        (is (= #{:unused-styles} (:disabled-rules opts))
            "config preserves disabled rule ids")
        (is (= [{:source-dir :source
                 :group-results [{:pseudo-in-main-map [{:kw :styles/broken}]}]}]
               (core/filter-disabled-rules run-results (:disabled-rules opts)))
            "configured rule is removed while sibling finding and source are preserved")))))

(deftest disable-rules-flag-overrides-config
  (let [options (:options (cli/parse-opts ["--disable-rules" "unused-subs"] core/cli-options))]
    (is (= #{:unused-subs}
           (:disabled-rules (baseline/merge-config {:disabled-rules #{:unused-styles}} options)))
        "flag replaces configured rules instead of adding to them")
    (is (= #{}
           (:disabled-rules (baseline/merge-config {:disabled-rules #{:unused-styles}} {:disabled-rules #{}})))
        "explicit empty set clears configured rules")))

(deftest resolve-baseline-path-test
  (is (= (disk/typed-path "/projects/myapp/.cljs-patrol/baseline.edn")
         (baseline/resolve-baseline-path nil [(disk/path "/projects/myapp")]))
      "defaults to source-dir/.cljs-patrol/baseline.edn")
  (is (= {:path (disk/path "./custom/baseline.edn")
          :text "./custom//baseline.edn"}
         (baseline/resolve-baseline-path "./custom//baseline.edn" [(disk/path "/projects/myapp")]))
      "explicit path overrides default and keeps typed text")
  (is (= [{:path nil
           :text ""}
          {:path nil
           :text "a\u0000b"}]
         (map #(baseline/resolve-baseline-path % [(disk/path "/projects/myapp")]) ["" "a\u0000b"]))
      "explicit path that names no file has no path")
  (is (= (disk/typed-path "src/myapp/.cljs-patrol/baseline.edn")
         (baseline/resolve-baseline-path nil [(disk/path "src/myapp") (disk/path "other")]))
      "works with relative source dirs, beside first one")
  (is (thrown? IllegalArgumentException (baseline/resolve-baseline-path nil [(disk/path "")]))
      "empty source dir names no folder to put baseline in"))

(def ^:private every-group
  [re-frame/group spade/group reagent/group typography/group a11y/group docstrings/group])

(deftest every-registered-rule-has-an-identity-test
  (testing "a rule a group can report is a rule the baseline can record"
    (let [issue {:kw :app.views/thing
                 :decl-kw :app.views/thing
                 :file "src/app/views.cljs"
                 :form "[:div {:aria-label \"x\"}]"
                 :row 12
                 :col 3}]
      (doseq [rule (->> every-group
                        (mapcat (comp keys group/rule->tier))
                        sort)]
        (is (some? (baseline/issue->identity rule issue))
            (str "issue->identity throws on an unregistered rule, so one finding of "
                 rule " breaks --baseline and --baseline-write for the whole project"))))))

(def ^:private assemble-groups #'core/assemble-groups)

(def ^:private probe-issue
  "A finding carrying every field any identity branch reads.

  The branches differ in what they key on, and a rule reaching none of them throws, so
  one issue with all the fields is enough to ask whether a rule is registered at all."
  {:kw :some.ns/some-var
   :decl-kw :some.ns/some-var
   :form "(some form)"
   :file "src/app/views.cljs"
   :row 12
   :effect ":dispatch-n"
   :selector ":&:hover"
   :selectors [":&:before" ":&:after"]})

(defn- declared-rules
  "Return every rule key a group declares, however it declares it.

  A group names its rules in two places and need not name one in both: `suggestions`
  explains a rule to the user, `rule->tier` places it in a severity tier. Either is enough
  for the rule to reach a result map, and so to reach the baseline."
  [rule-group]
  (into (set (keys (group/suggestions rule-group)))
        (keys (group/rule->tier rule-group))))

(deftest every-rule-has-a-baseline-identity-test
  (testing "a rule missing from every identity set crashes --baseline-write for its whole group"
    (doseq [rule-group (assemble-groups {} false)
            rule (declared-rules rule-group)]
      (is (map? (try (baseline/issue->identity rule probe-issue)
                     (catch clojure.lang.ExceptionInfo _ nil)))
          (str rule " (" (group/group-id rule-group) ") has no baseline identity — add it to a"
               " keyed-rules set in baseline.clj, or --baseline-write will throw on it")))))

(deftest normalize-form-test
  (testing "a form reads the same however it is wrapped"
    (is (= (parser/normalize-form "(deref #'ns/x)")
           (parser/normalize-form "(deref\n   #'ns/x\n )"))
        "a line break before a closing bracket leaves no space behind it")
    (is (= (parser/normalize-form "[:button {:on-click f} \"Save\"]")
           (parser/normalize-form "[:button\n {:on-click f}\n \"Save\"]")))
    (is (= "(f a b)" (parser/normalize-form "  ( f   a\n b )  "))
        "collapsed inside, trimmed outside, and no space against either bracket"))

  (testing "it does not merge forms that differ"
    (is (not= (parser/normalize-form "(deref #'ns/x)")
              (parser/normalize-form "(deref #'ns/y)")))))

(deftest inline-handler-baseline-uses-event-file-and-form
  (let [finding {:kw :on-click
                 :type :inline-handler-logic
                 :form "#(do (save) (close))"
                 :file "views.cljs"
                 :row 2
                 :col 21}
        identity (baseline/issue->identity :inline-handler-logic finding)]
    (is (= {:rule :inline-handler-logic
            :kind :on-click
            :file "views.cljs"
            :form "#(do (save) (close))"}
           identity)
        "handler identity keeps event and body")
    (is (= identity (baseline/issue->identity :inline-handler-logic (assoc finding :row 5 :col 8)))
        "formatting does not change handler identity")
    (is (not= identity (baseline/issue->identity :inline-handler-logic (assoc finding :kw :on-blur)))
        "different event has its own identity")))
