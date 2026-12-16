(ns cljs-patrol.groups.style-values-test
  (:require
   [cljs-patrol.baseline :as baseline]
   [cljs-patrol.core :as core]
   [cljs-patrol.disk :as disk]
   [cljs-patrol.group :as group]
   [cljs-patrol.groups.style-values :as style-values]
   [cljs-patrol.temp-dir :as temp-dir]
   [cljs-patrol.temp-project :as temp-project]
   [clojure.edn :as edn]
   [clojure.string :as str]
   [clojure.test :refer [deftest is]]))

(def ^:private entries
  '[{:properties #{:opacity}
     :allow #{0 1 "inherit" app.tokens/opacity-50}
     :message "Use an app.tokens/opacity-* token."}])

(def ^:private imports
  "(ns app.core (:require [spade.core :as spade :refer [defclass defattrs defglobal defkeyframes]] [app.tokens :as tokens] [other :as other]))\n")

(defn- findings
  ([source] (findings source entries))
  ([source config] (findings source config "app/core.cljs"))
  ([source config file]
   (let [run (temp-project/run-group (style-values/make-group config) {file (if (str/starts-with? source "(ns ") source (str imports source))})]
     (is (not (str/includes? (:errors run) "WARN:"))
         "source parses without warnings")
     (get-in run [:results :unlisted-style-value]))))

(defn- values [expression]
  (->> (str "(defclass whisper-tone [] {:opacity " expression "})")
       findings
       (mapv :value)))

(deftest defclass-reads-base-map
  (is (= ["0.5"] (mapv :value (findings "(defclass whisper-tone [] {:opacity 0.5})")))
      "base style value is reported"))

(deftest defclass-reads-nested-selector
  (is (= [[":section" ":a"]] (mapv :selector (findings "(defclass tile-tone [] [:section [:a {:opacity 0.5}]])")))
      "nested selector heads form the path"))

(deftest defattrs-reads-base-map
  (is (= ["0.5"] (mapv :value (findings "(defattrs whisper-tone [] {:opacity 0.5})")))
      "base style value is reported"))

(deftest defattrs-reads-nested-selector
  (is (= [[":section" ":a"]] (mapv :selector (findings "(defattrs tile-tone [] [:section [:a {:opacity 0.5}]])")))
      "nested selector heads form the path"))

(deftest defglobal-reads-base-map
  (is (= ["0.5"] (mapv :value (findings "(defglobal whisper-tone [] {:opacity 0.5})")))
      "base style value is reported"))

(deftest defglobal-reads-nested-selector
  (is (= [[":section" ":a"]] (mapv :selector (findings "(defglobal tile-tone [] [:section [:a {:opacity 0.5}]])")))
      "nested selector heads form the path"))

(deftest defkeyframes-reads-base-map
  (is (= ["0.5"] (mapv :value (findings "(defkeyframes whisper-tone [] {:opacity 0.5})")))
      "base style value is reported"))

(deftest defkeyframes-reads-nested-selector
  (is (= [[":section" ":a"]] (mapv :selector (findings "(defkeyframes tile-tone [] [:section [:a {:opacity 0.5}]])")))
      "nested selector heads form the path"))

(deftest other-declaration-left-alone
  (is (= [] (findings "(other/defclass whisper-tone [] {:opacity 0.5})"))
      "shape outside the read boundary is left alone"))

(deftest nested-declaration-left-alone
  (is (= [] (findings "(do (defclass whisper-tone [] {:opacity 0.5}))"))
      "shape outside the read boundary is left alone"))

(deftest hiccup-style-map-left-alone
  (is (= [] (findings "[:span {:style {:opacity 0.5}} label]"))
      "shape outside the read boundary is left alone"))

(deftest def-map-left-alone
  (is (= [] (findings "(def gauge-options {:opacity 0.5})"))
      "shape outside the read boundary is left alone"))

(deftest data-map-left-alone
  (is (= [] (findings "{:opacity 0.5}"))
      "shape outside the read boundary is left alone"))

(deftest at-media-map-left-alone
  (is (= [] (findings "(defclass whisper-tone [] (at-media {:opacity 0.5} {:opacity 0.4}))"))
      "shape outside the read boundary is left alone"))

(deftest conditional-map-left-alone
  (is (= [] (findings "(defclass whisper-tone [] (if p {:opacity 0.5} {}))"))
      "shape outside the read boundary is left alone"))

(deftest merge-map-left-alone
  (is (= [] (findings "(defclass whisper-tone [] (merge {:opacity 0.5} extra))"))
      "shape outside the read boundary is left alone"))

(deftest other-property-left-alone
  (is (= [] (findings "(defclass plaque-tone [] {:border-radius \"4px\"})"))
      "shape outside the read boundary is left alone"))

(deftest if-results
  (is (= ["0.4" "0.5"] (values "(if p 0.4 0.5)"))
      "only checked result values are reported"))

(deftest if-not-results
  (is (= ["0.4" "0.5"] (values "(if-not p 0.4 0.5)"))
      "only checked result values are reported"))

(deftest when-last-result
  (is (= ["0.5"] (values "(when p 0.4 0.5)"))
      "only checked result values are reported"))

(deftest when-not-last-result
  (is (= ["0.5"] (values "(when-not p 0.4 0.5)"))
      "only checked result values are reported"))

(deftest when-no-body
  (is (= [] (values "(when 0.5)"))
      "only checked result values are reported"))

(deftest case-results-and-default
  (is (= ["0.4" "0.5" "0.6"] (values "(case p :quiet 0.4 :loud 0.5 0.6)"))
      "only checked result values are reported"))

(deftest case-without-default
  (is (= ["0.4" "0.5"] (values "(case p :quiet 0.4 :loud 0.5)"))
      "only checked result values are reported"))

(deftest case-test-constants
  (is (= [] (values "(case p 0.5 0 0.4 1)"))
      "only checked result values are reported"))

(deftest cond-results
  (is (= ["0.4" "0.5"] (values "(cond p 0.4 :else 0.5)"))
      "only checked result values are reported"))

(deftest cond-tests
  (is (= [] (values "(cond 0.4 0 0.5 1)"))
      "only checked result values are reported"))

(deftest nested-branches
  (is (= ["0.4" "0.5" "0.6"] (values "(if p (when q (cond r (case s :quiet 0.4 0.5))) (if-not q 0.6 1))"))
      "only checked result values are reported"))

(deftest other-branch-head
  (is (= [] (values "(other/when p 0.5)"))
      "only checked result values are reported"))

(deftest number-off-list
  (is (= ["0.5"] (values "0.5"))
      "only checked result values are reported"))

(deftest number-on-list
  (is (= [] (values "1"))
      "only checked result values are reported"))

(deftest number-written-text
  (is (= ["1.0"] (values "1.0"))
      "only checked result values are reported"))

(deftest string-off-list
  (is (= ["\"0.5\""] (values "\"0.5\""))
      "only checked result values are reported"))

(deftest string-on-list
  (is (= [] (values "\"1\""))
      "only checked result values are reported"))

(deftest keyword-off-list
  (is (= [":quiet"] (values ":quiet"))
      "only checked result values are reported"))

(deftest keyword-on-list
  (is (= [] (values ":inherit"))
      "only checked result values are reported"))

(deftest important-space
  (is (= [] (values "\" 0 !important \""))
      "only checked result values are reported"))

(deftest important-no-space-uppercase
  (is (= [] (values "\"0!IMPORTANT\""))
      "only checked result values are reported"))

(deftest important-off-list
  (is (= ["\"0.5 !important\""] (values "\"0.5 !important\""))
      "only checked result values are reported"))

(deftest listed-aliased-token
  (is (= [] (values "tokens/opacity-50"))
      "only checked result values are reported"))

(deftest listed-full-token
  (is (= [] (values "app.tokens/opacity-50"))
      "only checked result values are reported"))

(deftest other-token-family
  (is (= ["tokens/border-2"] (values "tokens/border-2"))
      "only checked result values are reported"))

(deftest unlisted-full-token
  (is (= ["app.tokens/border-2"] (values "app.tokens/border-2"))
      "only checked result values are reported"))

(deftest unqualified-symbol
  (is (= [] (values "level"))
      "only checked result values are reported"))

(deftest undeclared-undotted-namespace
  (is (= [] (values "unknown/opacity-50"))
      "only checked result values are reported"))

(deftest nil-value
  (is (= [] (values "nil"))
      "only checked result values are reported"))

(deftest boolean-value
  (is (= [] (values "false"))
      "only checked result values are reported"))

(deftest true-value
  (is (= [] (values "true"))
      "only checked result values are reported"))

(deftest vector-value
  (is (= [] (values "[0.5]"))
      "only checked result values are reported"))

(deftest map-value
  (is (= [] (values "{:opacity 0.5}"))
      "only checked result values are reported"))

(deftest set-value
  (is (= [] (values "#{0.5}"))
      "only checked result values are reported"))

(deftest other-call
  (is (= [] (values "(str \"0.5\")"))
      "only checked result values are reported"))

(deftest multi-part-string
  (is (= ["\"8px 8px 0 0\""] (values "\"8px 8px 0 0\""))
      "only checked result values are reported"))

(deftest cljs-projection
  (is (= ["0.4"] (mapv :value (findings "#?(:clj (defclass whisper-tone [] {:opacity 0.5}) :cljs (spade/defclass ledger-tone [] {:opacity 0.4}))" entries "app/core.cljc")))
      "only cljs branch is read"))

(deftest clj-file-left-alone
  (is (empty? (findings "(defclass whisper-tone [] {:opacity 0.5})" entries "app/core.clj"))
      "clj files are outside the group"))

(deftest keyword-property-key
  (is (= [:opacity] (mapv :kw (findings "(defclass whisper-tone [] {:opacity 0.5})")))
      "keyword key matches its entry"))

(deftest string-property-key
  (is (= [:opacity] (mapv :kw (findings "(defclass whisper-tone [] {\"opacity\" 0.5})")))
      "string key matches by name"))

(deftest custom-property-key
  (is (= [":quiet"] (mapv :value (findings "(defclass whisper-tone [] {:--card-radius :quiet :--Card-radius :quiet})"
                                           [{:properties #{:--card-radius}
                                             :allow #{}
                                             :message "Use app.tokens/rounded-4."}])))
      "custom property keeps its case"))

(deftest local-branch-head
  (is (empty? (findings "(defclass tone [when level] {:opacity (when level 0.5)})"))
      "local named when stays a call"))

(deftest renamed-core-head
  (is (empty? (findings "(ns app.core (:require [spade.core :refer [defclass]] [cljs.core :refer [when] :rename {when whenever}])) (defclass tone [] {:opacity (whenever p 0.5)})"))
      "renamed core head stays a call"))

(deftest explicitly-qualified-core-head
  (is (= ["0.5"] (values "(cljs.core/when p 0.5)"))
      "qualified core name reads its result"))

(deftest referred-token-left-alone
  (is (empty? (findings "(ns app.core (:require [spade.core :refer [defclass]] [app.tokens :refer [border-2]])) (defclass memo-tone [] {:opacity border-2})"))
      "referred bare symbol stays unknown"))

(deftest multiple-properties-in-entry
  (is (= [:opacity :border-radius]
         (mapv :kw (findings "(defclass whisper-tone [] {:opacity 0.5 :border-radius 4})"
                             [{:properties #{:opacity :border-radius}
                               :allow #{}
                               :message "Use a token."}])))
      "every property in the entry applies"))

(deftest separate-entries
  (let [config (conj entries {:properties #{:border-radius}
                              :allow #{4}
                              :message "Use app.tokens/rounded-4."})
        found (findings "(defclass whisper-tone [] {:opacity 4 :border-radius 1})" config)]
    (is (= ["4" "1"] (mapv :value found))
        "each property uses only its own allow list")
    (is (= ["Use an app.tokens/opacity-* token." "Use app.tokens/rounded-4."] (mapv :hint found))
        "each finding uses its entry message")))

(deftest empty-allow
  (is (= ["0" "\"1\"" ":inherit" "tokens/opacity-50"]
         (mapv :value (findings "(defclass whisper-tone [] {:opacity (cond a 0 b \"1\" c :inherit :else tokens/opacity-50)})"
                                [(assoc (first entries) :allow #{})])))
      "empty allow list reports every checked value"))

(deftest no-config-registers-no-handler
  (is (= {} (group/parse-handlers (style-values/make-group)))
      "unconfigured group reads no file"))

(deftest nil-config-stops-run
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #":style-values must be a vector"
                        (style-values/make-group nil))
      "explicit nil is a malformed shape"))

(deftest empty-config
  (is (empty? (findings "(defclass whisper-tone [] {:opacity 0.5})" []))
      "empty configuration gives no finding"))

(deftest finding-position-and-text
  (let [found (first (findings "(defclass whisper-tone []\n  {:opacity (if p 1 0.5)})"))]
    (is (= {:kw :opacity
            :type :unlisted-style-value
            :top-level "whisper-tone"
            :selector []
            :value "0.5"
            :form "0.5"
            :row 3
            :col 21
            :hint "Use an app.tokens/opacity-* token."}
           (dissoc found :file :tier))
        "finding points at the branch result and carries the written text")
    (is (str/ends-with? (:file found) "app/core.cljs")
        "finding records the source file")))

(defn- identities [source]
  (into #{} (map #(baseline/issue->identity :unlisted-style-value (assoc % :file "app/core.cljs"))) (findings source)))

(deftest baseline-selector-separates-values
  (is (= 2 (count (identities "(defclass tile-tone [] [:a {:opacity 0.5}] [:b {:opacity 0.5}])")))
      "same value under another selector is new"))

(deftest baseline-line-move
  (is (= (identities "(defclass whisper-tone [] {:opacity 0.5})")
         (identities "\n\n(defclass whisper-tone []\n {:opacity 0.5})"))
      "moving a value to another line keeps its identity"))

(deftest baseline-other-value-change
  (is (= (identities "(defclass tile-tone [] [:section [:a {:opacity 0.5 :color :red}]])")
         (identities "(defclass tile-tone [] [:section [:a {:opacity 0.5 :color :blue}]])"))
      "another value in a child block is absent from the selector path"))

(deftest baseline-identical-values-collapse
  (is (= 1 (count (identities "(defclass whisper-tone [] {:opacity (if p 0.5 0.5)})")))
      "equal values at the same property and selector share an identity"))

(deftest baseline-identity-fields
  (is (= #{{:rule :unlisted-style-value
            :file "app/core.cljs"
            :name "tile-tone"
            :selector [":section" ":a"]
            :property :opacity
            :value "0.5"}}
         (identities "(defclass tile-tone [] [:section [:a {:opacity 0.5}]])"))
      "identity holds the file declaration selector property and written value"))

(deftest group-contract
  (let [g (style-values/make-group entries)
        off (style-values/make-group)]
    (is (= :style-values (group/group-id g))
        "group has its catalog id")
    (is (= "Style values" (group/group-name g))
        "group has its display name")
    (is (= {:unlisted-style-value :cleanup} (group/rule->tier g))
        "rule belongs to cleanup")
    (is (= {:unlisted-style-value :warning} (group/default-levels g))
        "rule defaults to warning")
    (is (= #{:cljs} (group/platforms g))
        "group reads cljs view")
    (is (= group/cljs-extensions (group/file-extensions g))
        "group reads cljs and cljc files")
    (is (= {:unlisted-style-value "unlisted-style-value"} (group/docs-anchors g))
        "rule links to its section")
    (is (= {:unlisted-style-value "Use a value from the property's allow list."} (group/suggestions g))
        "rule has a fallback suggestion")
    (is (false? (group/failed? g {:unlisted-style-value [{}]}))
        "cleanup findings use configured levels to block")
    (is (= [["Unlisted style values:" 2]] (group/summary-lines g {:unlisted-style-value [{} {}]}))
        "summary counts the findings")
    (is (nil? (group/summary-lines off {}))
        "disabled group has no summary")
    (is (= {} (group/parse-handlers off))
        "disabled group installs no handler")
    (is (= {:unlisted-style-value [{:type :unlisted-style-value}]}
           (group/analyze g {:usages [{:type :other} {:type :unlisted-style-value}]}))
        "analysis keeps only this rule's usages")))

(deftest config-map-stops-run
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #":style-values .*vector"
                        (style-values/make-group {}))
      "malformed shape is named in the error"))

(deftest config-list-stops-run
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #":style-values .*vector"
                        (style-values/make-group '()))
      "malformed shape is named in the error"))

(deftest config-false-stops-run
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #":style-values .*vector"
                        (style-values/make-group (edn/read-string "false")))
      "malformed shape is named in the error"))

(deftest entry-not-map-stops-run
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #":style-values .*entry must be a map"
                        (style-values/make-group [:opacity]))
      "malformed shape is named in the error"))

(deftest unknown-key-stops-run
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #":style-values .*unknown keys :extra"
                        (style-values/make-group [(assoc (first entries) :extra true)]))
      "malformed shape is named in the error"))

(deftest missing-properties-stops-run
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #":style-values .*:properties"
                        (style-values/make-group [(dissoc (first entries) :properties)]))
      "malformed shape is named in the error"))

(deftest empty-properties-stops-run
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #":style-values .*:properties"
                        (style-values/make-group [(assoc (first entries) :properties #{})]))
      "malformed shape is named in the error"))

(deftest properties-vector-stops-run
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #":style-values .*:properties"
                        (style-values/make-group [(assoc (first entries) :properties [:opacity])]))
      "malformed shape is named in the error"))

(deftest properties-string-stops-run
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #":style-values .*:properties"
                        (style-values/make-group [(assoc (first entries) :properties #{"opacity"})]))
      "malformed shape is named in the error"))

(deftest namespaced-property-stops-run
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #":style-values .*:properties"
                        (style-values/make-group [(assoc (first entries) :properties #{:app/opacity})]))
      "malformed shape is named in the error"))

(deftest missing-allow-stops-run
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #":style-values .*:allow"
                        (style-values/make-group [(dissoc (first entries) :allow)]))
      "malformed shape is named in the error"))

(deftest allow-vector-stops-run
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #":style-values .*:allow"
                        (style-values/make-group [(assoc (first entries) :allow [0])]))
      "malformed shape is named in the error"))

(deftest allow-keyword-stops-run
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #":style-values .*:allow"
                        (style-values/make-group [(assoc (first entries) :allow #{:inherit})]))
      "malformed shape is named in the error"))

(deftest allow-bare-symbol-stops-run
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #":style-values .*:allow"
                        (style-values/make-group [(assoc (first entries) :allow #{'opacity-50})]))
      "malformed shape is named in the error"))

(deftest allow-nil-stops-run
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #":style-values .*:allow"
                        (style-values/make-group [(assoc (first entries) :allow #{nil})]))
      "malformed shape is named in the error"))

(deftest allow-boolean-stops-run
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #":style-values .*:allow"
                        (style-values/make-group [(assoc (first entries) :allow #{true})]))
      "malformed shape is named in the error"))

(deftest missing-message-stops-run
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #":style-values .*:message"
                        (style-values/make-group [(dissoc (first entries) :message)]))
      "malformed shape is named in the error"))

(deftest message-number-stops-run
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #":style-values .*:message"
                        (style-values/make-group [(assoc (first entries) :message 1)]))
      "malformed shape is named in the error"))

(deftest message-blank-stops-run
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #":style-values .*:message"
                        (style-values/make-group [(assoc (first entries) :message "  ")]))
      "malformed shape is named in the error"))

(deftest duplicate-property-stops-run
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #":style-values .*names :opacity in more than one entry"
                        (style-values/make-group (conj entries (first entries))))
      "malformed shape is named in the error"))

(defn- run-main [& args]
  (let [exit (atom nil)
        out (with-out-str
              (binding [*err* (java.io.StringWriter.)]
                (with-redefs [core/exit! (fn [_ code]
                                           (reset! exit code)
                                           (throw (ex-info "exit" {::exit true})))]
                  (try
                    (apply core/-main args)
                    (catch clojure.lang.ExceptionInfo e
                      (when-not (::exit (ex-data e)) (throw e)))))))]
    {:exit @exit
     :out out}))

(deftest fixture-baseline-flow
  (temp-dir/with-dir "cljs-patrol-style-values"
    (fn [dir]
      (let [src (str dir "/src")
            source-path (disk/path src "app/core.cljs")
            config-path (str dir "/.cljs-patrol/config.edn")
            baseline-path (str src "/.cljs-patrol/baseline.edn")]
        (disk/write! source-path (slurp "test-projects/style-values-app/src/app/core.cljs"))
        (disk/write! (disk/path config-path) (slurp "test-projects/style-values-app/.cljs-patrol/config.edn"))
        (with-redefs [baseline/default-config-path config-path]
          (is (= 0 (:exit (run-main "--only" "style-values" "--baseline-write" src)))
              "baseline write succeeds")
          (is (= 2 (count (:issues (edn/read-string (slurp baseline-path)))))
              "baseline stores both fixture findings")
          (is (= 0 (:exit (run-main "--only" "style-values" "--baseline" src)))
              "recorded values pass the baseline")
          (disk/write! source-path (str/replace (slurp (str source-path)) "0.5" "0.4"))
          (is (= 1 (:exit (run-main "--only" "style-values" "--baseline" src)))
              "new value fails the baseline"))))))

(deftest malformed-config-stops-cli
  (with-redefs [baseline/read-config (constantly {:style-values '()})]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #":style-values must be a vector"
                          (core/-main "--only" "style-values" "--list-rules"))
        "cli stops before running with an invalid config")))

(deftest explicit-nil-config-stops-cli
  (with-redefs [baseline/read-config (constantly {:style-values nil})]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #":style-values must be a vector"
                          (core/-main "--only" "style-values" "--list-rules"))
        "explicit nil reaches the config check")))

(def ^:private styled-projects
  ["test-projects/style-values-app/src" "test-projects/spade-selector-app/src" "test-projects/re-frame-spade-app/src"])

(deftest configured-test-projects-report-values
  (with-redefs [baseline/read-config (constantly {:style-values entries})]
    (is (str/includes? (:out (apply run-main "--only" "style-values" styled-projects)) "unlisted-style-value")
        "projects hold unlisted values")))

(deftest unconfigured-test-projects-report-nothing
  (with-redefs [baseline/read-config (constantly {})]
    (let [{:keys [exit out]} (apply run-main "--only" "style-values" styled-projects)]
      (is (= 0 exit)
          "run succeeds")
      (is (not (str/includes? out "unlisted-style-value"))
          "no value is reported without config"))))

(deftest list-rules-shows-style-values
  (with-redefs [baseline/read-config (constantly {})]
    (let [{:keys [exit out]} (run-main "--only" "style-values" "--list-rules")]
      (is (= 0 exit)
          "list rules succeeds")
      (is (str/includes? out "unlisted-style-value")
          "opt-in rule stays visible without config")
      (is (str/includes? out "warning")
          "catalog displays warning level")
      (is (str/includes? out "cleanup")
          "catalog displays cleanup tier"))))

(deftest if-test-left-alone
  (is (empty? (values "(if 0.5 0 1)"))
      "if test is not a result position"))

(deftest mixed-property-set-stops-run
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #":style-values :properties"
                        (style-values/make-group [(assoc (first entries) :properties #{:opacity :app/radius})]))
      "one valid property cannot hide a namespaced property"))

(deftest config-error-shows-namespaced-keys
  (let [entry {:app/opacity 1
               :app/radius 2}
        error (try (style-values/make-group [entry]) (catch clojure.lang.ExceptionInfo e e))]
    (is (str/includes? (ex-message error) "{:app/opacity 1, :app/radius 2}")
        "error prints the full key namespace beside each name")
    (is (= {:style-values entry} (ex-data error))
        "error retains the rejected entry")))

(deftest renamed-spade-head-reads-values
  (is (= ["0.5"]
         (mapv :value (findings "(ns app.core (:require [spade.core :refer [defclass] :rename {defclass style}])) (style whisper-tone [] {:opacity 0.5})")))
      "resolved spade head is read after a rename"))

(deftest renamed-spade-head-keeps-local-branch
  (is (empty? (findings "(ns app.core (:require [spade.core :refer [defclass] :rename {defclass style}])) (style whisper-tone [when level] {:opacity (when level 0.5)})"))
      "renamed declaration still binds its parameters"))

(deftest declaration-name-excludes-metadata
  (is (= ["whisper-tone"]
         (mapv :top-level (findings "(defclass ^:private whisper-tone [] {:opacity 0.5})")))
      "declaration name excludes its metadata"))

(deftest discarded-form-before-value
  (is (= ["0.5"] (values "#_0.4 0.5"))
      "value after a discarded form is read"))

(deftest discarded-form-before-key
  (is (= ["0.5"] (mapv :value (findings "(defclass whisper-tone [] {#_:color :opacity 0.5})")))
      "key after a discarded form is read"))

(deftest discarded-form-in-case
  (is (empty? (values "(case level #_:old 0.5 1)"))
      "discarded form does not turn a case constant into a result"))

(deftest discarded-form-in-if
  (is (= ["0.4"] (values "(if #_0.5 hushed? 0.4 1)"))
      "discarded form does not shift the results"))

(deftest discarded-form-before-declaration-name
  (is (= ["whisper-tone"] (mapv :top-level (findings "(defclass #_old whisper-tone [] {:opacity 0.5})")))
      "name after a discarded form is recorded"))

(defn- selector-paths [block]
  (->> (str "(defclass tile-tone [] [:section " block " [:a {:opacity 0.5}]])")
       findings
       (mapv :selector)))

(deftest selector-path-excludes-namespaced-map
  (is (= [[":section" ":a"]] (selector-paths "#:css{\"color\" :red}"))
      "namespaced sibling map stays out of the path"))

(deftest selector-path-excludes-annotated-map
  (is (= [[":section" ":a"]] (selector-paths "^:wide {:color :red}"))
      "sibling map with metadata stays out of the path"))

(deftest selector-path-excludes-discarded-form
  (is (= [[":section" ":a"]] (selector-paths "#_:old"))
      "discarded form stays out of the path"))
