(ns cljs-patrol.groups.style-values-test
  (:require
   [cljs-patrol.baseline :as baseline]
   [cljs-patrol.core :as core]
   [cljs-patrol.disk :as disk]
   [cljs-patrol.group :as group]
   [cljs-patrol.groups.style-values :as style-values]
   [cljs-patrol.parser :as parser]
   [cljs-patrol.temp-dir :as temp-dir]
   [cljs-patrol.temp-project :as temp-project]
   [clojure.edn :as edn]
   [clojure.string :as str]
   [clojure.test :refer [deftest is]]
   [rewrite-clj.zip :as z]))

(def ^:private entries
  '[{:properties #{:opacity}
     :allow #{0 1 "inherit" app.tokens/opacity-50}
     :message "Use an app.tokens/opacity-* token."}])

(def ^:private imports
  "(ns app.core (:require [spade.core :as spade :refer [defclass defattrs defglobal defkeyframes]] [app.tokens :as tokens] [other :as other]))\n")

(defn- results-by-rule
  ([source config] (results-by-rule source config "app/core.cljs"))
  ([source config file]
   (let [run (temp-project/run-group (style-values/make-group config) {file (if (str/starts-with? source "(ns ") source (str imports source))})]
     (is (not (str/includes? (:errors run) "WARN:"))
         "source parses without warnings")
     (:results run))))

(defn- findings
  ([source] (findings source entries))
  ([source config] (:unlisted-style-value (results-by-rule source config)))
  ([source config file] (:unlisted-style-value (results-by-rule source config file))))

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

(deftest def-map-left-alone
  (is (= [] (findings "(def gauge-options {:opacity 0.5})"))
      "shape outside the read boundary is left alone"))

(deftest data-map-left-alone
  (is (= [] (findings "{:opacity 0.5}"))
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
  (is (= ["[0.5]"] (concat (values "[0.5]") (values "[0]")))
      "Garden prints the only element of a vector"))

(deftest map-value
  (is (= [] (values "{:opacity 0.5}"))
      "only checked result values are reported"))

(deftest set-value
  (is (= [] (values "#{0.5}"))
      "only checked result values are reported"))

(deftest other-call
  (is (= [] (values "(fade-step \"0.5\")"))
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
    (is (= {:comma-joined-value :bugs
            :str-joined-value :cleanup
            :unlisted-style-value :cleanup}
           (group/rule->tier g))
        "only the commas are a bug")
    (is (= {:comma-joined-value :error
            :str-joined-value :warning
            :unlisted-style-value :warning}
           (group/default-levels g))
        "only the commas block by default")
    (is (= #{:cljs} (group/platforms g))
        "group reads cljs view")
    (is (= group/cljs-extensions (group/file-extensions g))
        "group reads cljs and cljc files")
    (is (= {:comma-joined-value "comma-joined-value"
            :str-joined-value "str-joined-value"
            :unlisted-style-value "unlisted-style-value"}
           (group/docs-anchors g))
        "each rule links to its section")
    (is (= {:comma-joined-value "Garden joins a flat vector with commas, which this property does not take. Write [[…]] for spaces."
            :str-joined-value "Write the values as [[…]], and Garden joins them with spaces."
            :unlisted-style-value "Use a value from the property's allow list."}
           (group/suggestions g))
        "each rule has a suggestion")
    (is (false? (group/failed? g {:unlisted-style-value [{}]}))
        "cleanup findings use configured levels to block")
    (is (true? (group/failed? g {:comma-joined-value [{}]}))
        "commas fail the run")
    (is (= [["Unlisted style values:" 2] ["Values joined with commas:" 1] ["Values joined with str:" 3]]
           (group/summary-lines g {:comma-joined-value [{}]
                                   :str-joined-value [{} {} {}]
                                   :unlisted-style-value [{} {}]}))
        "summary counts the findings of each rule")
    (is (= [["Values joined with commas:" 0] ["Values joined with str:" 0]] (group/summary-lines off {}))
        "summary without config has no line for the allow lists")
    (is (= #{:handle-file} (set (keys (group/parse-handlers off))))
        "props are read only with config")
    (is (= {:comma-joined-value []
            :str-joined-value []
            :unlisted-style-value [{:type :unlisted-style-value
                                    :hint "Use a token."}]}
           (group/analyze g {:usages [{:type :other}
                                      {:type :unlisted-style-value
                                       :entry {:allow #{}
                                               :message "Use a token."}
                                       :property :opacity
                                       :renderings [[\1]]}]}))
        "analysis keeps only this rule's usages")))

(deftest config-map-with-unknown-key-stops-run
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #":style-values has unknown keys :extra"
                        (style-values/make-group {:extra true}))
      "unknown key is named in the error"))

(deftest config-map-with-entries-not-vector-stops-run
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #":entries must be a vector"
                        (style-values/make-group {:entries (first entries)}))
      "malformed entries are named in the error"))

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
          "rule of a config-gated group stays visible without config")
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

(defn- found-values
  ([source] (found-values source entries))
  ([source config] (mapv :value (findings source config))))

(defn- project-values [files]
  (->> (temp-project/run-group (style-values/make-group entries) files)
       :results
       :unlisted-style-value
       (mapv (juxt :top-level :selector :value))))

(deftest merge-arguments
  (is (= ["0.4" "0.7"] (found-values "(defclass plinth-tone [hoisted?] (merge {:opacity 0.4} (when hoisted? {:opacity 0.7})))"))
      "every argument of merge is read"))

(deftest conditional-maps
  (is (= ["0.4" "0.7"] (found-values "(defclass plinth-tone [hoisted?] (if hoisted? {:opacity 0.4} {:opacity 0.7}))"))
      "both results are read"))

(deftest cond-thread-steps
  (is (= ["0.3" "0.45" "0.6"]
         (found-values "(defclass latch-tone [latched? dim?] (cond-> {:opacity 0.3} latched? (assoc :color :red :opacity 0.45) dim? (merge {:opacity 0.6})))"))
      "base map and assoc and merge steps are read"))

(deftest cond-thread-test-left-alone
  (is (empty? (found-values "(defclass latch-tone [props] (cond-> {:color :red} (= props {:opacity 0.45}) (assoc :opacity 1)))"))
      "map in a test is no style"))

(deftest thread-steps
  (is (= ["0.3" "0.45"] (found-values "(defclass latch-tone [] (-> {:opacity 0.3} (assoc :opacity 0.45)))"))
      "first form and assoc step are read"))

(deftest unknown-thread-step-left-alone
  (is (empty? (found-values "(defclass latch-tone [] (-> {:color :red} (other/tint {:opacity 0.45})))"))
      "step with another head is not read"))

(deftest assoc-call
  (is (= ["0.3" "0.45"] (found-values "(defclass latch-tone [] (assoc {:opacity 0.3} :opacity 0.45))"))
      "map and added value are read"))

(deftest at-media-body
  (is (= ["0.6"] (found-values "(defattrs glow-tone [] (at-media {:opacity 0.2} {:opacity 0.6}))"))
      "body is read and the query is not"))

(deftest at-media-required-from-garden
  (is (= ["0.6"] (found-values (str "(ns app.core (:require [garden.stylesheet :as sheet] [spade.core :refer [defattrs]]))\n"
                                    "(defattrs glow-tone [] (sheet/at-media {:opacity 0.2} [:a {:opacity 0.6}]))")))
      "aliased at-rule is read"))

(deftest at-media-of-another-namespace-left-alone
  (is (empty? (found-values "(defattrs glow-tone [] (other/at-media {:min-width 1} {:opacity 0.6}))"))
      "another at-media is not read"))

(deftest local-merge-left-alone
  (is (empty? (found-values "(defclass plinth-tone [merge] (merge {:opacity 0.4}))"))
      "local named merge is not core merge"))

(deftest unknown-call-left-alone
  (is (empty? (found-values "(defclass plinth-tone [] (other/mix {:opacity 0.4}))"))
      "call that is not on the fixed list is not read"))

(deftest selector-around-call
  (is (= [["plinth-tone" [":&:hover"] "0.4"]]
         (map (juxt :top-level :selector :value)
              (findings "(defclass plinth-tone [p] [:&:hover (when p {:opacity 0.4})])")))
      "selector holds the head and not the call"))

(deftest selector-call-left-alone
  (is (empty? (found-values "(defclass plinth-tone [p] [(when p {:opacity 0.4}) {:color :red}])"))
      "first form of a selector vector is a selector"))

(deftest variable-with-allowed-fallback
  (is (empty? (values "\"var(--panel-shown, 0)\""))
      "allowed fallback passes"))

(deftest variable-with-unlisted-fallback
  (is (= ["\"var(--panel-shown, 0.3)\""] (values "\"var(--panel-shown, 0.3)\""))
      "unlisted fallback is reported"))

(deftest variable-with-nested-fallback
  (is (= ["\"var(--a, var(--b, 0.3))\""]
         (concat (values "\"var(--a, var(--b, 0))\"") (values "\"var(--a, var(--b, 0.3))\"")))
      "innermost fallback decides"))

(deftest variable-without-fallback
  (is (= ["\"var(--panel-shown)\""] (values "\"var(--panel-shown)\""))
      "variable without a fallback has nothing to check"))

(deftest variable-with-empty-fallback
  (is (= ["\"var(--panel-shown,)\""] (values "\"var(--panel-shown,)\""))
      "empty fallback is not on the list"))

(deftest two-variables-in-one-string
  (is (= ["\"var(--a, 0) var(--b, 0.3)\""]
         (concat (values "\"var(--a, 0) var(--b, 0)\"") (values "\"var(--a, 0) var(--b, 0.3)\"")))
      "each fallback is checked"))

(deftest shared-style-in-same-file
  (is (= [["bare-lever" [":&:disabled"] "0.5"]]
         (map (juxt :top-level :selector :value)
              (findings "(def bare-lever (list {:cursor :pointer} [:&:disabled {:opacity 0.5}]))\n(defclass lever-tone [] bare-lever {:display :flex})\n(defclass crank-tone [] bare-lever)")))
      "shared style is reported once at its def"))

(deftest shared-style-in-other-file
  (is (= [["bare-lever" [] "0.5"]]
         (project-values {"app/shared.cljs" "(ns app.shared)\n(def bare-lever {:opacity 0.5})"
                          "app/core.cljs" "(ns app.core (:require [app.shared :as shared] [spade.core :refer [defclass]]))\n(defclass lever-tone [] shared/bare-lever)"}))
      "use through an alias reaches the def"))

(deftest referred-shared-style
  (is (= [["bare-lever" [] "0.5"]]
         (project-values {"app/shared.cljs" "(ns app.shared)\n(def bare-lever {:opacity 0.5})"
                          "app/core.cljs" "(ns app.core (:require [app.shared :refer [bare-lever]] [spade.core :refer [defclass]]))\n(defclass lever-tone [] bare-lever)"}))
      "use through a refer reaches the def"))

(deftest shared-style-through-shared-style
  (is (= ["0.5"] (found-values "(def base {:opacity 0.5})\n(def bare-lever (merge base {:color :red}))\n(defclass lever-tone [] bare-lever)"))
      "chain of shared styles is followed"))

(deftest shared-style-cycle
  (is (= ["0.5"] (found-values "(def a (list b {:opacity 0.5}))\n(def b (list a))\n(defclass lever-tone [] a)"))
      "cycle ends"))

(deftest unused-def-left-alone
  (is (empty? (found-values "(def gauge-options {:opacity 0.5})\n(defclass lever-tone [] {:color :red})"))
      "def that no style uses is data"))

(deftest parameter-named-like-def
  (is (empty? (found-values "(def gauge-options {:opacity 0.5})\n(defclass lever-tone [gauge-options] gauge-options)"))
      "parameter hides the def"))

(deftest inline-style-map
  (is (= [["badge" [":span.note" ":style"] "0.6"]]
         (map (juxt :top-level :selector :value) (findings "(defn badge [label] [:span.note {:style {:opacity 0.6}} label])")))
      "style prop of an element is read"))

(deftest inline-style-call
  (is (= ["0.6"] (found-values "(defn badge [p] [:span {:style (merge {:color :red} (when p {:opacity 0.6}))}])"))
      "call in a style prop is read"))

(deftest inline-style-on-component
  (is (= ["0.6"] (found-values "(defn badge [] [other/panel {:style {:opacity 0.6}}])"))
      "style prop of a component is read"))

(deftest inline-shared-style
  (is (= ["0.6"] (found-values "(def faint {:opacity 0.6})\n(defn badge [] [:span {:style faint}])"))
      "style prop reaches a shared style"))

(deftest local-inline-style-left-alone
  (is (empty? (found-values "(def faint {:opacity 0.6})\n(defn badge [faint] [:span {:style faint}])"))
      "parameter hides the def"))

(deftest event-vector-left-alone
  (is (empty? (found-values "(defn save [] (re-frame.core/dispatch [:save {:style {:opacity 0.6}}]))"))
      "event payload is data"))

(deftest chart-options-left-alone
  (is (empty? (found-values "(defn chart [] [other/chart {:options {:series [{:opacity 0.5 :lineStyle {:opacity 0.8}}]}}])"))
      "chart options are data"))

(def ^:private component-entries
  (assoc-in entries [0 :components] '#{app.glyphs/spinner}))

(defn- glyph-values [source]
  (found-values (str "(ns app.core (:require [app.glyphs :as glyphs :refer [spinner]]))\n" source) component-entries))

(deftest component-prop-in-data-map
  (is (= ["\"0.45\""] (glyph-values "(def stage->symbol {:waiting [glyphs/spinner {:size 16 :opacity \"0.45\"}]})"))
      "listed component is read in a data map"))

(deftest component-prop-in-data-vector
  (is (= ["0.45"] (glyph-values "(def symbols [[glyphs/spinner {:opacity 0.45}]])"))
      "listed component is read in a data vector"))

(deftest referred-component-prop
  (is (= ["0.45"] (glyph-values "(defn wait [] [spinner {:opacity 0.45}])"))
      "referred component is read"))

(deftest other-component-left-alone
  (is (empty? (glyph-values "(defn wait [] [glyphs/arrow {:opacity 0.45}])"))
      "component that is not listed is not read"))

(deftest local-component-left-alone
  (is (empty? (glyph-values "(defn wait [spinner] [spinner {:opacity 0.45}])"))
      "parameter hides the component"))

(deftest quoted-component-left-alone
  (is (empty? (glyph-values "(def sample '[glyphs/spinner {:opacity 0.45}])"))
      "quoted vector is data"))

(deftest component-wildcard
  (is (= ["0.45"] (found-values "(ns app.core (:require [app.glyphs :as glyphs]))\n(defn wait [] [glyphs/arrow {:opacity 0.45}])"
                                (assoc-in entries [0 :components] '#{app.glyphs/*})))
      "wildcard covers every component of the namespace"))

(deftest components-vector-stops-run
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #":components must be"
                        (style-values/make-group (assoc-in entries [0 :components] '[app.glyphs/spinner])))
      "components are a set"))

(deftest components-bare-symbol-stops-run
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #":components must be"
                        (style-values/make-group (assoc-in entries [0 :components] '#{spinner})))
      "component has a namespace"))

(def ^:private reagent-imports
  "(ns app.core (:require [app.tokens :as tokens] [reagent.core :as r] [app.glyphs :as glyphs]))\n")

(defn- hiccup-values [options source]
  (found-values (str reagent-imports source) (update entries 0 merge options)))

(deftest merge-props-call
  (is (= ["0.2"] (hiccup-values {} "(defn glyph [props] [glyphs/bar (r/merge-props props {:style {:opacity 0.2}})])"))
      "style in a merged props map is read"))

(deftest merge-props-on-component
  (is (= ["0.2"] (hiccup-values {:components '#{app.glyphs/bar}} "(defn glyph [props] [glyphs/bar (r/merge-props props {:opacity 0.2})])"))
      "prop in a merged props map is read"))

(deftest nested-props-map
  (is (= [["menu" ["glyphs/item" ":icon-props"] "0.2"]]
         (map (juxt :top-level :selector :value)
              (findings (str reagent-imports "(defn menu [] [glyphs/item {:icon-props {:weight :fill :opacity 0.2}}])")
                        (assoc-in entries [0 :nested-props] #{:icon-props}))))
      "named nested prop is read on any component"))

(deftest nested-props-with-style
  (is (= ["0.2"] (hiccup-values {:nested-props #{:icon-props}} "(defn menu [] [glyphs/item {:icon-props {:style {:opacity 0.2}}}])"))
      "style inside a nested prop is read"))

(deftest nested-props-inside-nested-props
  (is (= ["0.2"] (hiccup-values {:nested-props #{:icon-props :row-props}} "(defn menu [] [glyphs/item {:row-props {:icon-props {:opacity 0.2}}}])"))
      "nested props are followed to any depth"))

(deftest unnamed-nested-props-left-alone
  (is (empty? (hiccup-values {:nested-props #{:icon-props}} "(defn menu [] [glyphs/item {:options {:opacity 0.2}}])"))
      "nested prop without config is data"))

(deftest all-components
  (is (= ["0.05"] (hiccup-values {:components :all} "(defn menu [] [glyphs/row {:opacity 0.05}])"))
      "every component is read"))

(deftest all-components-same-namespace
  (is (= ["0.05"] (hiccup-values {:components :all} "(defn row [props] [:div])\n(defn menu [] [row {:opacity 0.05}])"))
      "component of the same file is read"))

(deftest all-components-nested-data-left-alone
  (is (empty? (hiccup-values {:components :all} "(defn menu [] [glyphs/chart {:options {:series [{:opacity 0.05}]}}])"))
      "nested data is not a prop"))

(deftest all-components-binding-vector-left-alone
  (is (empty? (hiccup-values {:components :all} "(defn menu [] (let [options {:opacity 0.05}] (draw options)))"))
      "let vector is no element"))

(deftest inline-style-binding-vector-left-alone
  (is (empty? (hiccup-values {} "(defn menu [] (let [options {:style {:opacity 0.05}}] (draw options)))"))
      "let vector is no element"))

(deftest all-components-event-left-alone
  (is (empty? (hiccup-values {:components :all} "(defn menu [] (re-frame.core/dispatch [glyphs/event {:opacity 0.05}]))"))
      "event vector is data"))

(deftest all-components-tag-left-alone
  (is (empty? (hiccup-values {:components :all} "(defn menu [] [:rect {:opacity 0.05}])"))
      "attribute of a tag is no component prop"))

(deftest string-call-of-one-literal
  (is (= ["(str \"0.5\")"] (values "(str \"0.5\")"))
      "str does not hide a raw value"))

(deftest string-call-joins-literals
  (is (= ["(str \"0.\" 5)"] (values "(str \"0.\" 5)"))
      "joined text is checked"))

(deftest string-call-with-listed-text
  (is (empty? (values "(str \"0\" \" !important\")"))
      "joined text on the list passes"))

(deftest string-call-with-token-fallback
  (is (= ["(str \"var(--a, \" tokens/border-2 \")\")"]
         (concat (values "(str \"var(--a, \" tokens/opacity-50 \")\")")
                 (values "(str \"var(--a, \" tokens/border-2 \")\")")))
      "token in a fallback is checked"))

(deftest string-call-parts
  (is (= ["(str tokens/opacity-50 \" 4px\")"]
         (concat (values "(str tokens/opacity-50 \" 0 \" tokens/opacity-50 \" 1\")")
                 (values "(str tokens/opacity-50 \" 4px\")")))
      "each part is checked"))

(deftest string-call-with-unknown-part
  (is (= ["(str level \" 4px\")"]
         (concat (values "(str level \"px\")") (values "(str level)") (values "(str (scale 2) \" 0\")") (values "(str level \" 4px\")")))
      "text joined to a local is unknown and a full part beside it is checked"))

(deftest string-call-with-calculation
  (is (empty? (values "(str \"calc(\" tokens/border-2 \" - 1px)\")"))
      "calculation with a form is unknown"))

(deftest string-call-in-branch
  (is (= ["(str \"0.5\")"] (values "(if p (str \"0.5\") 0)"))
      "str in a result is checked"))

(deftest empty-string-call
  (is (= ["(str)"] (values "(str)"))
      "empty text is not on the list"))

(deftest local-str-left-alone
  (is (empty? (found-values "(defclass tone [str] {:opacity (str \"0.5\")})"))
      "local named str is not core str"))

(deftest string-with-listed-parts
  (is (empty? (values "\"0 1\""))
      "string passes when each part is on the list"))

(deftest string-with-unlisted-part
  (is (= ["\"0 4px\""] (values "\"0 4px\""))
      "one unlisted part is enough"))

(deftest split-keeps-parentheses-together
  (is (= ["\"calc(0 + 1)\""] (values "\"calc(0 + 1)\""))
      "function is one part"))

(deftest multiline-string-call
  (is (= ["(str \"0\" \".5\")"] (values "(str \"0\"\n     \".5\")"))
      "line break is not part of the value text"))

(deftest nested-props-vector-stops-run
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #":nested-props must be"
                        (style-values/make-group (assoc-in entries [0 :nested-props] [:icon-props])))
      "nested props are a set"))

(deftest nested-props-namespaced-stops-run
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #":nested-props must be"
                        (style-values/make-group (assoc-in entries [0 :nested-props] #{:app/icon-props})))
      "nested prop has no namespace"))

(deftest declaration-without-parameters
  (is (= ["0.5"] (found-values "(defglobal page {:opacity 0.5})"))
      "first form after the name is read"))

(deftest shared-style-with-docstring
  (is (= ["0.5"] (found-values "(def bare-lever \"Shared lever.\" {:opacity 0.5})\n(defclass lever-tone [] bare-lever)"))
      "docstring is not the value"))

(deftest selector-with-two-heads
  (is (= [[":a :b"]] (map :selector (findings "(defclass tile-tone [] [:a :b {:opacity 0.5}])")))
      "every selector is in the path"))

(deftest nested-parentheses-stay-in-one-part
  (is (empty? (found-values "(defclass tile-tone [] {:opacity \"0 calc((1) + 2)\"})"
                            (update-in entries [0 :allow] conj "calc((1) + 2)")))
      "listed function is one part"))

(deftest component-by-full-name
  (is (= ["0.45"] (found-values "(defn wait [] [app.glyphs/spinner {:opacity 0.45}])" component-entries))
      "full namespace needs no require"))

(deftest undeclared-alias-left-alone
  (is (empty? (found-values "(defn wait [] [nowhere/spinner {:opacity 0.45}])" (assoc-in entries [0 :components] '#{nowhere/spinner})))
      "unknown alias names no component"))

(deftest all-components-in-data-map
  (is (= ["0.45"] (hiccup-values {:components :all} "(def stage->symbol {:waiting {:icon [glyphs/spinner {:opacity 0.45}]}})"))
      "component in a data map is read"))

(deftest components-mixed-set-stops-run
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #":components must be"
                        (style-values/make-group (assoc-in entries [0 :components] '#{app.glyphs/spinner spinner})))
      "every component has a namespace"))

(deftest nested-props-mixed-set-stops-run
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #":nested-props must be"
                        (style-values/make-group (assoc-in entries [0 :nested-props] #{:icon-props "icon-props"})))
      "every nested prop is a keyword"))

(deftest icon-font-character
  (is (= ["\"\\ue900\"" "\"\\ue000\""] (concat (values "\"\\ue900\"") (values "\"\\ue000\"")))
      "private-use character is text"))

(deftest string-call-with-many-arguments
  (is (empty? (values (str "(str " (str/join " " (repeat 9000 "level")) ")")))
      "number of arguments has no limit"))

(deftest string-call-symbol-is-not-text
  (is (= ["(str tokens/border-2)"]
         (found-values "(defclass tone [] {:opacity (str tokens/border-2)})" (update-in entries [0 :allow] conj "\\ue000")))
      "symbol never equals a listed text"))

(deftest string-call-literal-text
  (is (= ["(str nil \"0.5\")" "(str true)" "(str 1.5)"]
         (mapcat values ["(str 0x01)" "(str 1.0)" "(str nil \"0.5\")" "(str true)" "(str 1.5)"]))
      "literals have the text that ClojureScript prints"))

(deftest fallback-with-quotes-and-escapes
  (is (empty? (found-values "(defclass tone [] {:opacity \"var(--x, 'a)b c')\"} [:a {:opacity \"var(--a\\\\ b, 1)\"}])"
                            (update-in entries [0 :allow] conj "'a)b c'")))
      "quoted parenthesis and escaped space are text"))

(deftest fallback-with-comma
  (is (empty? (found-values "(defclass tone [] {:opacity \"var(--x, a, b)\"})" (update-in entries [0 :allow] conj "a, b")))
      "fallback is everything after the first comma"))

(deftest two-variables-without-space
  (is (= ["\"var(--a, 0)var(--b, 0)\""] (values "\"var(--a, 0)var(--b, 0)\""))
      "two joined calls are not one call"))

(deftest conditional-child-is-no-props-map
  (is (= ["0.6"] (hiccup-values {:components :all} "(defn view [p] [glyphs/panel (when p [:span {:opacity 0.3 :style {:opacity 0.6}}])])"))
      "child element is read once and as itself"))

(deftest named-component-in-event-left-alone
  (is (empty? (glyph-values "(defn save [] (re-frame.core/dispatch [spinner {:opacity 0.5}]))"))
      "event payload is data"))

(deftest named-component-in-declaration
  (is (= 1 (count (found-values "(defclass tone [] [app.glyphs/spinner {:opacity 0.5}])" component-entries)))
      "value in a declaration is reported once"))

(deftest qualified-binding-left-alone
  (is (empty? (hiccup-values {:components :all} "(defn view [] (binding [glyphs/*options* {:opacity 0.5}] 1))"))
      "binding vector is no element"))

(deftest local-component-inline-style
  (is (= ["0.5"] (found-values "(defn render [component] [component {:style {:opacity 0.5}}])"))
      "style prop needs no known component"))

(deftest def-used-before-local-of-same-name
  (is (= ["0.5"] (found-values "(def faint {:opacity 0.5})\n(defn view [] (let [element [:div {:style faint}] faint {}] element))"))
      "later binding does not hide the def"))

(deftest namespaced-props-left-alone
  (is (empty? (hiccup-values {:components :all
                              :nested-props #{:icon}}
                             "(defn view [] [glyphs/panel {:chart/style {:opacity 0.5} :chart/icon {:opacity 0.5} :chart/opacity 0.5}])"))
      "prop with a namespace is data"))

(deftest global-style-uses-shared-style
  (is (= ["0.5"] (found-values "(def faint {:opacity 0.5})\n(defglobal page [:body faint])"))
      "first selector is no parameter list"))

(deftest nested-shared-style-keeps-its-entry
  (is (= ["0.5"]
         (found-values "(def shade {:opacity 0.5 :width 0.7})\n(defn view [] [:span {:icon {:style shade}}])"
                       [(assoc (first entries) :nested-props #{:icon})
                        {:properties #{:width}
                         :allow #{}
                         :message "Use a token."}]))
      "shared style is read for the entry that reached it"))

(deftest literal-with-line-break-keeps-its-text
  (is (= ["\"a\n b\""] (values "\"a\n b\""))
      "value text of a literal is the source"))

(deftest selector-call-before-map-stays-in-path
  (is (= [[":a (when p :b)"]] (map :selector (findings "(defclass tone [p] [:a (when p :b) {:opacity 0.5}])")))
      "path of a map written in the vector holds every form before it"))

(deftest redefined-shared-style-left-alone
  (is (empty? (found-values "(def faint {:opacity 0.5})\n(def faint {})\n(defclass tone [] faint)"))
      "name with two defs is ambiguous"))

(deftest renamed-merge-props
  (is (= ["0.5"] (found-values "(ns app.core (:require [reagent.core :refer [merge-props] :rename {merge-props combine}]))\n(defn view [props] [:div (combine props {:style {:opacity 0.5}})])"))
      "renamed Reagent call is followed"))

(deftest threaded-merge-props
  (is (= ["0.5"] (found-values "(defclass tone [] (-> {} (reagent.core/merge-props {:opacity 0.5})))"))
      "merge-props step is read"))

(deftest other-at-rules
  (is (= ["0.6" "0.7"] (found-values "(defclass tone [] (at-supports {:opacity 0.2} {:opacity 0.6}) (at-container {:opacity 0.2} {:opacity 0.7}))"))
      "bodies are read and conditions are not"))

(deftest escaped-space-stays-in-its-part
  (is (empty? (found-values "(defclass tone [] {:opacity \"0 a\\\\ b\"})" (update-in entries [0 :allow] conj "a\\ b")))
      "escape keeps the next character in the part"))

(deftest other-function-has-no-fallback
  (is (= ["\"url(--x, 0)\""] (values "\"url(--x, 0)\""))
      "only var has a fallback"))

(deftest variable-name-starts-with-two-dashes
  (is (= ["\"var(x, 0)\""] (values "\"var(x, 0)\""))
      "other name makes no variable"))

(deftest shared-block-that-looks-like-an-element
  (is (= ["0.5"] (found-values "(def tag :a)\n(def block [tag {:opacity 0.5}])\n(defclass link [] block)" (assoc-in entries [0 :components] :all)))
      "value is reported once"))

(deftest renamed-declaration-with-symbol-selector
  (is (= ["0.5"] (found-values "(ns app.core (:require [spade.core :refer [defclass] :rename {defclass css}]))\n(def tag :a)\n(css link [] [tag {:opacity 0.5}])" (assoc-in entries [0 :components] :all)))
      "value is reported once"))

(deftest for-let-bindings-left-alone
  (is (empty? (found-values "(defn view [xs] (for [x xs :let [options {:style {:opacity 0.5}}]] options))"))
      "bindings after :let are no element"))

(deftest local-component-with-all
  (is (= ["0.5"] (hiccup-values {:components :all} "(defn view [component] [component {:opacity 0.5}])"))
      "component passed as an argument is a component"))

(deftest string-call-number-text
  (is (= ["(str 1e-2)"] (values "(str 1e-2)"))
      "number off the list is reported"))

(deftest string-call-number-text-on-list
  (is (empty? (found-values "(defclass tone [] {:opacity (str 1e-2)} [:a {:opacity (str 0.0)}] [:b {:opacity (str ::auto)}])"
                            (update-in entries [0 :allow] conj 0.01)))
      "number has its plain text and an auto-resolved keyword is unknown"))

(deftest variable-set-to-listed-values
  (is (empty? (found-values "(defclass tone [] {\"--tone\" tokens/opacity-50} [:&:hover {:--tone 0}] [:a {:opacity \"var(--tone)\"}])"))
      "variable needs no entry when every value it gets is on the list"))

(deftest variable-set-to-unlisted-value
  (is (= ["0.3"] (found-values "(defclass tone [] {\"--tone\" 0.3 :opacity \"var(--tone)\"} [:&:hover {\"--tone\" 1}])"))
      "only the raw value is reported, at the place that sets the variable"))

(deftest variable-set-in-another-file
  (is (= [["tone-size" [] "0.3"]]
         (project-values {"app/a.cljs" "(ns app.a (:require [spade.core :refer [defclass]])) (defclass tone [] {:opacity \"var(--tone)\"})"
                          "app/b.cljs" "(ns app.b (:require [spade.core :refer [defclass]])) (defclass tone-size [] {\"--tone\" 0.3})"}))
      "variable is followed across files"))

(deftest variable-set-in-style-prop
  (is (= ["0.3"] (found-values "(defclass tone [] {:opacity \"var(--tone)\"}) (defn view [] [:div {:style {\"--tone\" 0.3}}])"))
      "inline style can set a variable"))

(deftest variable-set-in-def
  (is (= ["0.3"] (found-values "(def base {\"--tone\" 0.3}) (defclass tone [] {:opacity \"var(--tone)\"})"))
      "shared style can set a variable"))

(deftest variable-set-in-branch
  (is (= ["0.3"] (found-values "(defclass tone [on?] {\"--tone\" (if on? 1 0.3) :opacity \"var(--tone)\"})"))
      "each branch of the value is checked"))

(deftest variable-set-to-local
  (is (empty? (found-values "(defclass tone [level] {\"--tone\" level :opacity \"var(--tone)\"})"))
      "unknown value is left alone"))

(deftest variable-set-by-unknown-call
  (is (empty? (found-values "(defclass tone [] {\"--tone\" (other/level) :opacity \"var(--tone)\"})"))
      "variable counts as set although its value is not known"))

(deftest variable-set-to-unlisted-token
  (is (= ["tokens/border-2"] (found-values "(defclass tone [] {\"--tone\" tokens/border-2 :opacity \"var(--tone)\"})"))
      "token of another family is reported where the variable is set"))

(deftest variable-set-to-another-variable
  (is (= ["0.3"] (found-values "(defclass tone [] {\"--a\" \"var(--b)\" \"--b\" 0.3 :opacity \"var(--a)\"})"))
      "chain is followed to its value"))

(deftest variable-set-to-unset-variable
  (is (= ["\"var(--b)\""] (found-values "(defclass tone [] {\"--a\" \"var(--b)\" :opacity \"var(--a)\"})"))
      "end of the chain is reported"))

(deftest variable-cycle-ends
  (is (empty? (found-values "(defclass tone [] {\"--a\" \"var(--b)\" \"--b\" \"var(--a)\" :opacity \"var(--a)\"})"))
      "cycle has no raw value"))

(deftest variable-with-fallback-is-followed
  (is (= ["0.3"] (found-values "(defclass tone [] {\"--tone\" 0.3 :opacity \"var(--tone, 0)\"})"))
      "listed fallback does not hide a raw value"))

(deftest variable-with-unlisted-fallback-and-value
  (is (= ["\"var(--tone, 0.2)\""] (found-values "(defclass tone [] {\"--tone\" 1 :opacity \"var(--tone, 0.2)\"})"))
      "unlisted fallback is reported although the variable is set"))

(deftest listed-variable-is-not-followed
  (is (empty? (found-values "(defclass tone [] {\"--tone\" 0.3 :opacity \"var(--tone)\"})" (update-in entries [0 :allow] conj "var(--tone)")))
      "entry for the variable accepts it as written"))

(deftest unused-variable-left-alone
  (is (empty? (found-values "(defclass tone [] {\"--tone\" 0.3 :width \"var(--tone)\"})"))
      "variable counts only when a configured property reads it"))

(deftest variable-in-unused-shared-style-left-alone
  (is (empty? (found-values "(def base {:opacity \"var(--tone)\"}) (defclass tone [] {\"--tone\" 0.3})"))
      "property in a def that no style uses does not read the variable"))

(deftest variable-used-by-two-entries
  (is (= [["0.3" "a"] ["\"4px\"" "b"]]
         (mapv (juxt :value :hint)
               (findings "(defclass tone [] {\"--a\" 0.3 \"--b\" \"4px\" :opacity \"var(--a)\" :border-radius \"var(--b)\"})"
                         [{:properties #{:opacity}
                           :allow #{0}
                           :message "a"}
                          {:properties #{:border-radius}
                           :allow #{0}
                           :message "b"}])))
      "each variable is checked against the list of the property that reads it"))

(deftest variable-finding-shape
  (is (= [{:kw :--tone
           :top-level "tone"
           :selector [":&:hover"]
           :value "0.3"
           :hint "Use an app.tokens/opacity-* token."}]
         (mapv #(select-keys % [:kw :top-level :selector :value :hint :items :entry])
               (findings "(defclass tone [] {:opacity \"var(--tone)\"} [:&:hover {\"--tone\" 0.3}])")))
      "finding names the variable as its property"))

(def ^:private token-file
  "(ns app.parts) (def shown app.tokens/opacity-50) (def shown-again shown) (def raw 0.3) (def line app.tokens/border-2)")

(defn- values-with-tokens [value]
  (project-values {"app/parts.cljs" token-file
                   "app/a.cljs" (str "(ns app.a (:require [app.parts :as parts] [spade.core :refer [defclass]])) (defclass tone [] {:opacity " value "})")}))

(deftest alias-of-listed-token
  (is (empty? (concat (values-with-tokens "parts/shown") (values-with-tokens "parts/shown-again")))
      "def of a listed token passes, also through another def"))

(deftest alias-of-other-value
  (is (= [["tone" [] "parts/raw"] ["tone" [] "parts/line"]]
         (concat (values-with-tokens "parts/raw") (values-with-tokens "parts/line")))
      "def of a raw value or another token is reported where the style uses it"))

(deftest alias-cycle-ends
  (is (= ["app.core/a"] (found-values "(def a b) (def b a) (defclass tone [] {:opacity app.core/a})"))
      "cycle never reaches a listed token"))

(deftest infinite-number-and-ratio-in-string-call
  (is (= ["0.5"] (found-values "(defclass tone [] {:--a (str ##Inf) :--b (str ##NaN) :--c (str 1/3) :opacity 0.5})"))
      "number without a known text does not stop the run"))

(deftest variable-beside-unlisted-fallback
  (is (= ["0.3" "\"var(--a, 0.2)\""] (found-values "(defclass tone [] {:--a 0.3 :opacity \"var(--a, 0.2)\"})"))
      "raw fallback and the value of the variable are both reported"))

(deftest variable-part-beside-unlisted-part
  (is (= ["\"0.6 var(--b)\""] (found-values "(defclass tone [] {:--b 0.4 :opacity \"0.6 var(--b)\"})"))
      "value is reported where it is written, and the variable is not followed"))

(def ^:private shadow-entries
  '[{:properties #{:box-shadow}
     :allow #{"none" app.tokens/shadow-s}
     :message "Use an app.tokens/shadow-* token."}])

(deftest variable-part-of-reported-shadow
  (is (= ["\"inset 0 0 0 1px var(--ring, transparent)\""]
         (found-values "(defclass ring-tone [] {\"--ring\" tokens/border-2}) (defclass ring [] {:box-shadow \"inset 0 0 0 1px var(--ring, transparent)\"})"
                       shadow-entries))
      "color of the ring is not checked against the shadow list"))

(deftest variable-part-beside-unlisted-token
  (is (= ["(str \"0 0 var(--halo) \" tokens/ink)"]
         (found-values "(defclass halo [] {:--halo \"8px\" :box-shadow (str \"0 0 var(--halo) \" tokens/ink)})"
                       shadow-entries))
      "token part reports the value, and the variable is not followed"))

(deftest variable-parts-beside-allowed-parts
  (is (= ["\"5px\""]
         (found-values "(defclass corner [] {:--r \"5px\" :border-radius \"var(--r) var(--r) 0 0\"})"
                       [{:properties #{:border-radius}
                         :allow #{0}
                         :message "Use a radius token."}]))
      "variable is followed when every other part is allowed"))

(deftest variable-part-beside-aliased-token
  (is (= ["\"5px\""]
         (found-values "(def small app.tokens/opacity-50) (defclass corner [] {:--r \"5px\" :opacity (str app.core/small \" var(--r)\")})"))
      "token part that can pass does not stop the variable from being followed"))

(deftest variable-in-shadow-after-literal-comma-left-alone
  (is (= ["\"0 0 black, var(--layer)\""]
         (found-values "(defclass layered [] {:--layer \"0 0 red\" :box-shadow \"0 0 black, var(--layer)\"})" shadow-entries))
      "one string is one element, so its raw text stops the variable"))

(deftest variable-part-beside-raw-fallback
  (is (= ["\"var(--offsets, 0 0) var(--ink)\""]
         (found-values "(defclass inked [] {:--ink \"red\" :box-shadow \"var(--offsets, 0 0) var(--ink)\"})" shadow-entries))
      "raw fallback in another part stops the variable from being followed"))

(deftest listed-layer-with-variables
  (is (empty? (found-values "(defclass framed [] {:--a 0.3 :--b 0.4 :box-shadow [[\"0 0 black\"] [\"var(--a) var(--b)\"]]})"
                            [{:properties #{:box-shadow}
                              :allow #{"0 0 black" "var(--a) var(--b)"}
                              :message "Use a shadow token."}]))
      "layer written as on the list is not looked up"))

(def ^:private radius-entries-with
  (fn [allow] [{:properties #{:border-radius}
                :allow allow
                :message "Use a radius token."}]))

(deftest variable-beside-listed-garden-element
  (is (= ["\"5px\""] (found-values "(defclass corner [] {:--r \"5px\" :border-radius [[\"0 0\" \"var(--r)\"]]})" (radius-entries-with #{"0 0"})))
      "element on the list is not raw, so the variable is followed"))

(deftest listed-garden-element-with-variable
  (is (empty? (found-values "(defclass corner [] {:--r \"5px\" :border-radius [[\"var(--r) 0\" 0]]})" (radius-entries-with #{"var(--r) 0" 0})))
      "element on the list is not looked inside"))

(deftest variable-part-with-own-raw-fallback
  (is (= ["\"var(--r, 5px) 0\""] (found-values "(defclass corner [] {:--r \"6px\" :border-radius \"var(--r, 5px) 0\"})" (radius-entries-with #{0})))
      "raw fallback of the variable part reports the layer where it is written"))

(deftest deeply-nested-fallbacks
  (is (= [] (found-values (str "(defclass deep [] {:opacity \"" (apply str (repeat 30 "var(--a,")) "0" (apply str (repeat 30 ")")) "\"})")))
      "each fallback is read once"))

(deftest literal-comma-is-raw
  (is (= ["\"0, 1\""] (found-values "(defclass tone [] {:opacity \"0, 1\"})" (assoc-in entries [0 :allow] #{0 1})))
      "list names whole values"))

(deftest empty-value-is-raw
  (is (= ["\"\"" "\" \""] (found-values "(defclass tone [] {:opacity \"\"}) (defclass hush [] {:opacity \" \"})"))
      "value with no text is raw"))

(deftest variable-part-in-other-shadow
  (is (= ["\"8px\"" "[[\"0 2px var(--blur)\"] [\"var(--layer)\"]]"]
         (found-values "(defclass layered [] {:--blur \"4px\" :--layer \"8px\" :box-shadow [[\"0 2px var(--blur)\"] [\"var(--layer)\"]]})"
                       shadow-entries))
      "variable that is a whole shadow after a comma is still followed"))

(deftest variable-set-in-nested-style-prop
  (is (= ["0.3"] (found-values "(defn view [] [other/item {:icon-props {:style {:--x 0.3 :opacity \"var(--x, 0)\"}}}])"
                               (assoc-in entries [0 :nested-props] #{:icon-props})))
      "style in a configured nested prop can set a variable"))

(deftest equal-selectors-keep-the-later-read
  (is (= [["tag (merge {:opacity 0.3})"]]
         (mapv :selector (findings "(def tag :a) (def block [tag (merge {:opacity 0.3}) {}]) (defclass link [] block)"
                                   (assoc-in entries [0 :components] :all))))
      "baseline identity of a value that two readers find is stable"))

(deftest ambiguous-alias-is-not-followed
  (is (= [["tone" [] "app.parts/tok"] ["tone" [] "app.parts/tok"] ["tone" [] "app.parts/tok"]]
         (mapcat (fn [[one other]]
                   (project-values {"app/p1.cljs" (str "(ns app.parts) (def tok " one ")")
                                    "app/p2.cljs" (str "(ns app.parts) (def tok " other ")")
                                    "app/z.cljs" "(ns app.z (:require [spade.core :refer [defclass]])) (defclass tone [] {:opacity app.parts/tok})"}))
                 [["app.tokens/opacity-50" "app.tokens/border-2"]
                  ["app.tokens/border-2" "app.tokens/opacity-50"]
                  ["0.3" "app.tokens/opacity-50"]]))
      "file order does not decide what a name means"))

(deftest variable-read-by-two-lists-has-both-hints
  (is (= [["a b"] ["a b"]]
         (map (fn [properties]
                (map :hint (findings (str "(defclass tone [] {:--x 0.3 " properties "})")
                                     [{:properties #{:opacity}
                                       :allow #{0}
                                       :message "a"}
                                      {:properties #{:width}
                                       :allow #{1}
                                       :message "b"}])))
              [":opacity \"var(--x)\" :width \"var(--x)\"" ":width \"var(--x)\" :opacity \"var(--x)\""]))
      "one finding names every list that the value is not on"))

(deftest string-key-with-slash-sets-no-variable
  (is (= ["\"var(--x)\""] (found-values "(def routes {\"pages/--x\" 0}) (defclass tone [] {:opacity \"var(--x)\"})"))
      "only a key that starts with two hyphens sets a variable"))

(deftest lookups-cross-source-directories
  (temp-dir/with-dir "cljs-patrol-style-values"
    (fn [dir]
      (let [views (str dir "/views")
            theme (str dir "/theme")]
        (disk/write! (disk/path views "a.cljs") "(ns app.a (:require [spade.core :refer [defclass]])) (defclass tone [] {:opacity \"var(--x, 0)\"} [:a {:opacity app.b/shown}])")
        (disk/write! (disk/path theme "b.cljs") "(ns app.b (:require [spade.core :refer [defclass]])) (def shown app.tokens/opacity-50) (defclass base [] {:--x 0.3})")
        (is (= [[] ["0.3"]]
               (->> (binding [*err* (java.io.StringWriter.)]
                      (core/run-all (mapv #(hash-map :path (disk/path %) :text %) [views theme])
                                    [(style-values/make-group entries)]))
                    (map #(mapv :value (get-in % [:group-results 0 :unlisted-style-value])))))
            "value is reported once, in the directory that sets the variable")))))

(deftest computed-key-sets-no-variable
  (is (= ["0.5"] (found-values "(defclass tone [shade] {shade 0.3 (other/key) 0.3 :opacity 0.5})"))
      "key that is not a string or a keyword is left alone"))

(deftest string-call-with-smallest-plain-number
  (is (= ["(str 0.000001)"] (values "(str 0.000001)"))
      "smallest number that prints without an exponent has a known text"))

(def ^:private radius-entries
  '[{:properties #{:border-radius :transition}
     :allow #{0 app.tokens/radius-4 "1px solid"}
     :message "Use a radius token."}])

(defn- radius-findings
  ([value] (radius-findings ":border-radius" value))
  ([property value]
   (mapv (juxt :value :hint) (findings (str "(defclass tone [on? size] {" property " " value "})") radius-entries))))

(defn- commas
  ([source] (commas source []))
  ([source config] (->> (results-by-rule source config)
                        :comma-joined-value
                        (mapv (juxt :kw :value)))))

(deftest nested-vector-with-listed-values
  (is (empty? (mapcat radius-findings ["[[tokens/radius-4 tokens/radius-4 0 0]]"
                                       "[[tokens/radius-4 \"0\" :!important]]"
                                       "[[\"1px\" :solid]]"
                                       "[[0 \"0 0\"]]"
                                       "[[(if on? tokens/radius-4 0) 0]]"]))
      "each element is checked against the list"))

(deftest nested-vector-with-raw-value
  (is (= [["[[tokens/radius-4 \"5px\"]]" "Use a radius token."]
          ["[[tokens/border-2 0]]" "Use a radius token."]
          ["[[(if on? \"5px\" 0) 0]]" "Use a radius token."]
          ["[[(str \"5\" \"px\") 0]]" "Use a radius token."]]
         (mapcat radius-findings ["[[tokens/radius-4 \"5px\"]]"
                                  "[[tokens/border-2 0]]"
                                  "[[(if on? \"5px\" 0) 0]]"
                                  "[[(str \"5\" \"px\") 0]]"]))
      "value that is not on the list is reported with the whole vector"))

(deftest vector-with-unknown-elements
  (is (empty? (mapcat radius-findings ["[[size 0]]" "[[(other/size) 0]]" "[[nil 0]]" "[]" "[[]]"]))
      "element without a known text is left alone"))

(deftest branches-in-vector
  (is (= [["[[(if on? \"1px\" \"2px\") :solid]]" "Use a radius token."]
          ["[[0 (if on? 0 \"5px\")]]" "Use a radius token."]
          ["[[(if on? (str size \"\\\\\") \"5px\")]]" "Use a radius token."]]
         (mapcat radius-findings ["[[(if on? \"1px\" \"1px\") :solid]]"
                                  "[[(if on? \"1px\" \"2px\") :solid]]"
                                  "[[0 (if on? 0 \"5px\")]]"
                                  "[[(if on? (str size \"\\\\\") \"5px\")]]"]))
      "each result is checked together with the other elements"))

(deftest branch-in-vector-that-gives-a-vector
  (is (= [["[(if on? [0 0] [0 \"5px\"])]" "Use a radius token."]]
         (mapcat radius-findings ["[(if on? [0 0] [0 tokens/radius-4])]" "[(if on? [0 0] [0 \"5px\"])]"]))
      "elements of the inner vector are checked"))

(deftest listed-element-with-a-space
  (is (= [["[\"1px solid\" \"1px dashed\"]" "Use a radius token."]]
         (mapcat #(radius-findings ":transition" %) ["[\"1px solid\" 0]" "[\"1px solid\" \"1px dashed\"]"]))
      "element is on the list as a whole"))

(deftest empty-text-in-vector
  (is (= [["[\"\"]" "Use a radius token."] ["[[\"\" \"\"]]" "Use a radius token."]]
         (mapcat radius-findings ["[\"\"]" "[[\"\" \"\"]]"]))
      "empty text is not on the list"))

(deftest flat-vector-without-config
  (is (= [[:flex-flow "[:row :wrap]"] [:padding "[tokens/space-8 (gap size)]"]]
         (commas "(defclass tone [size] {:flex-flow [:row :wrap] :padding [tokens/space-8 (gap size)]})"))
      "every property that takes values with spaces is checked"))

(deftest flat-vector-for-grid-and-transform
  (is (= [:border-image-width :grid-gap :grid-template-columns :transform]
         (mapv first (commas "(defclass tone [] {:border-image-width [1 2] :grid-gap [1 2] :grid-template-columns [1 2] :transform [1 2]})")))
      "less common properties that never take commas are checked"))

(defn- found-places
  ([source] (found-places source entries))
  ([source config] (mapv (juxt :top-level :kw :value) (findings source config))))

(deftest bare-def-of-raw-value
  (is (= [["lifted" :lifted "0.3"]] (found-places "(def ^:private lifted 0.3) (defclass tone [] {:opacity lifted})"))
      "value of the def is reported at the def"))

(deftest bare-def-of-listed-token
  (is (empty? (found-places "(def half tokens/opacity-50) (defclass tone [] {:opacity half})"))
      "def of a listed token passes"))

(deftest bare-def-of-unlisted-token
  (is (= [["edge" :edge "tokens/border-2"]] (found-places "(def edge tokens/border-2) (defclass tone [] {:opacity edge})"))
      "token of another family is reported at the def"))

(deftest bare-def-of-string-call
  (is (= [["dim" :dim "(str \"0.\" 3)"]] (found-places "(def dim (str \"0.\" 3)) (defclass tone [] {:opacity dim})"))
      "text of a str call in the def is checked"))

(deftest bare-def-chain
  (is (= [["raw" :raw "0.3"]] (found-places "(def raw 0.3) (def shown raw) (defclass tone [] {:opacity shown})"))
      "chain of defs is followed to its value"))

(deftest bare-def-used-twice
  (is (= [["dim" :dim "0.3"]] (found-places "(def dim 0.3) (defclass tone [] {:opacity dim}) (defclass hush [] {:opacity dim})"))
      "def is reported once"))

(deftest bare-def-of-map-left-alone
  (is (empty? (found-places "(def data {:level 0.3}) (defclass tone [] {:opacity data})"))
      "def of a map gives no value"))

(deftest bare-def-not-used-left-alone
  (is (empty? (found-places "(def dim 0.3) (defclass tone [] {:opacity 1})"))
      "def that no style reads is data"))

(deftest bare-symbol-without-def-left-alone
  (is (empty? (found-places "(defclass tone [] {:opacity level})"))
      "symbol that the run does not define stays unknown"))

(deftest bare-parameter-left-alone
  (is (empty? (found-places "(def level 0.3) (defclass tone [level] {:opacity level})"))
      "parameter hides the def of the same name"))

(deftest bare-local-in-style-prop-left-alone
  (is (empty? (found-places "(def level 0.3) (defn view [] (let [level 1] [:div {:style {:opacity level}}]))"))
      "local hides the def of the same name"))

(deftest bare-def-in-style-prop
  (is (= [["level" :level "0.3"]] (found-places "(def level 0.3) (defn view [] [:div {:style {:opacity level}}])"))
      "inline style reads the def"))

(deftest referred-def-in-run
  (is (= [["raw" [] "0.3"]]
         (project-values {"app/parts.cljs" "(ns app.parts) (def raw 0.3)"
                          "app/a.cljs" "(ns app.a (:require [app.parts :refer [raw]] [spade.core :refer [defclass]])) (defclass tone [] {:opacity raw})"}))
      "referred def of another file is reported at the def"))

(deftest bare-def-of-multi-line-string
  (is (= [["dim" :dim "\"0.3\n\""]] (found-places "(def dim \"0.3\n\") (defclass tone [] {:opacity dim})"))
      "multi-line string in the def is checked"))

(deftest bare-def-in-string-call-left-alone
  (is (empty? (found-places "(def dim 1.0) (defclass tone [] {:opacity (str dim)})"))
      "str can print the value in another way"))

(deftest bare-def-in-vector-left-alone
  (is (empty? (found-places "(def gap \"8px\") (defclass tone [] {:padding [[gap 0]]})"
                            [{:properties #{:padding}
                              :allow #{0 "8px 0"}
                              :message "Use a spacing token."}]))
      "part of a Garden vector stays unknown"))

(deftest bare-def-with-unread-value-is-ambiguous
  (is (empty? (project-values {"app/p1.cljs" "(ns app.parts) (def dim 0.3)"
                               "app/p2.cljs" "(ns app.parts) (def dim [1])"
                               "app/a.cljs" "(ns app.a (:require [app.parts :refer [dim]] [spade.core :refer [defclass]])) (defclass tone [] {:opacity dim})"}))
      "def whose value is not read still counts as a second def"))

(deftest bare-def-of-vector-left-alone
  (is (= [[] []]
         (let [config [{:properties #{:padding}
                        :allow #{0 1}
                        :message "Use a spacing token."}]
               source "(def gap (if wide? [0.3 1] 1)) (defn view [] [:div {:style {:padding gap}}])"
               run (results-by-rule source config)]
           [(:unlisted-style-value run) (:comma-joined-value run)]))
      "vector in the def can be props data, which Garden does not read"))

(deftest bare-def-in-two-files-left-alone
  (is (empty? (project-values {"app/p1.cljs" "(ns app.parts) (def dim 0.3)"
                               "app/p2.cljs" "(ns app.parts) (def dim 0.4)"
                               "app/a.cljs" "(ns app.a (:require [app.parts :refer [dim]] [spade.core :refer [defclass]])) (defclass tone [] {:opacity dim})"}))
      "name with two defs in the run is ambiguous"))

(deftest evidence-without-config
  (let [loc (z/of-string (str imports "(def data {:--asset \"abc\"}) (def timeout 30) (defclass tone [] {:--size \"1px\"})"))
        evidence-types (fn [config]
                         (let [{:keys [handle-file]} (group/parse-handlers (style-values/make-group config))]
                           (->> (handle-file loc (parser/find-ns-info loc) "app/core.cljs")
                                :usages
                                (map :type)
                                set)))]
    (is (= #{} (evidence-types []))
        "variables and token names are not collected")
    (is (= #{::style-values/variable ::style-values/alias ::style-values/constant} (evidence-types entries))
        "allow lists need them")))

(deftest flat-vector-with-config
  (is (= [[[:border-radius "[\"5px\" 0]"]] ["Use a radius token."]]
         (let [source "(defclass tone [] {:border-radius [\"5px\" 0]})"]
           [(commas source radius-entries) (mapv :hint (findings source radius-entries))]))
      "commas and a raw value are separate findings"))

(deftest flat-vector-of-listed-values
  (is (= [[] [[:border-radius "[tokens/radius-4 0]"]]]
         (let [source "(defclass tone [] {:border-radius [tokens/radius-4 0]})"]
           [(findings source radius-entries) (commas source radius-entries)]))
      "only the commas are wrong"))

(deftest vectors-inside-a-vector
  (is (= [[:margin "[[0 0] [0 0]]"]] (commas "(defclass tone [] {:margin [[0 0] [0 0]]})"))
      "commas stand between the inner vectors"))

(deftest vectors-without-commas-in-their-css
  (is (empty? (commas "(defclass tone [on?] {:margin [[0 :auto]] :padding [0] :gap [[(if on? 0 1) 0]] :inset [(if on? [0 1] [1 0])] :flex []})"))
      "vector with one element gives no comma"))

(deftest flat-vector-for-property-with-commas
  (is (empty? (commas "(defclass tone [] {:transition [0 1] :font-family [:Arial :serif] :outline-offset [0 0] :box-shadow [[0 0] [1 1]]})"))
      "other properties are left alone"))

(deftest flat-vector-in-branch
  (is (= [[:margin "[0 1]"] [:padding "[1 0]"]]
         (commas "(defclass tone [on?] (merge {:margin (if on? [0 1] 0)} (when on? {:padding [1 0]})))"))
      "values and style maps of a branch are read"))

(deftest flat-vector-in-nested-selector
  (is (= [[:margin "[0 1]"]] (commas "(defattrs tone [] [:&:hover [:a {:margin [0 1]}]])"))
      "nested selectors are read"))

(deftest flat-vector-in-shared-style
  (is (= [[:margin "[0 1]"]]
         (commas "(def row {:margin [0 1]}) (def unused {:margin [1 1]}) (defclass tone [] row)"))
      "shared style is read when a Spade style uses it"))

(deftest flat-vector-in-props
  (is (empty? (commas "(defn view [] [:div {:margin [0 1] :style {:margin [0 1]}}])"))
      "Garden does not read props"))

(deftest flat-vector-in-variable
  (is (= [[:border-radius "[[\"5px\" 0]]" "Use a radius token."]]
         (mapv #(into [:border-radius] %) (radius-findings ":border-radius \"var(--r)\" :--r" "[[\"5px\" 0]]")))
      "variable is checked for the property that reads it")
  (is (= [[:--r "[0 0]"]] (commas "(defclass tone [] {:border-radius \"var(--r)\" :--r [0 0]})" radius-entries))
      "commas in the variable are reported for a configured property"))

(deftest flat-vector-in-variable-without-config
  (is (empty? (commas "(defclass tone [] {:margin \"var(--m)\" :--m [0 0]})"))
      "variables are followed only for a configured property"))

(deftest flat-vector-baseline-identity
  (is (= {:rule :comma-joined-value
          :file "app/core.cljs"
          :name "tone"
          :selector [":a"]
          :property :margin
          :value "[0 1]"}
         (->> (results-by-rule "(defclass tone [] [:a {:margin [0\n 1]}])" [])
              :comma-joined-value
              first
              (#(assoc % :file "app/core.cljs"))
              (baseline/issue->identity :comma-joined-value)))
      "identity holds the declaration selector property and value"))

(deftest variable-in-vector
  (is (= [["\"5px\"" "Use a radius token."]] (radius-findings ":--r \"5px\" :border-radius" "[[\"var(--r)\" 0]]"))
      "variable in an element is followed"))

(deftest vector-with-separator-after-open-quote
  (is (= [["[[\"'\" \"5px\"]]" "Use a radius token."]] (radius-findings "[[\"'\" \"5px\"]]"))
      "elements stay apart"))

(deftest vector-in-props-left-alone
  (is (empty? (findings "(defn view [] [other/item {:opacity [0 0.5] :style {:opacity [0.5]}}])" (assoc-in entries [0 :components] :all)))
      "vector in a props map is data"))

(deftest vector-layout-is-no-part-of-identity
  (is (= (repeat 3 ["[[\"5px\" 0]]" "Use a radius token."])
         (mapcat radius-findings ["[[\"5px\"\n 0]]" "[[\"5px\" 0\n  ]\n]" "[\n [\n\"5px\" 0]]"]))
      "line breaks do not change the text of a vector"))

(defn- joins
  ([source] (joins source []))
  ([source config] (->> (results-by-rule source config)
                        :str-joined-value
                        (mapv (juxt :kw :value)))))

(deftest str-with-spaces-without-config
  (is (= [[:border "(str \"1px solid \" tokens/ink)"] [:padding "(str size \"px 4px\")"]]
         (joins "(defclass tone [size] {:border (str \"1px solid \" tokens/ink) :padding (str size \"px 4px\")})"))
      "str that gives several values is reported"))

(deftest str-with-a-missing-space
  (is (= [[:border "(str \"2px solid\" tokens/ink)"]]
         (joins "(defclass tone [] {:border (str \"2px solid\" tokens/ink)})"))
      "text before a token without a space is reported"))

(deftest str-with-one-value
  (is (empty? (joins "(defclass tone [size] {:padding (str size \"px\") :margin (str \"calc(\" size \" - 4px)\") :gap (str \" \" size \" \")})"))
      "one value and spaces inside parentheses are left alone"))

(deftest str-with-important
  (is (empty? (joins "(defclass tone [size] {:margin (str size \" 4px !important\")})"))
      "Garden vector cannot write important"))

(deftest str-for-property-with-commas
  (is (empty? (joins "(defclass tone [size] {:font-family (str \"Lato\" \" \" \"serif\") :transition (str \"opacity \" size)})"))
      "other properties are left alone"))

(deftest str-inside-a-vector
  (is (empty? (joins "(defclass tone [size] {:margin [[(str size \"px\") 0]] :border [[(str size \" solid\") 0]]})"))
      "element of a vector is left alone"))

(deftest value-of-another-rule
  (is (empty? (joins "(defclass tone [] {:margin [0 1] :border-radius \"5px\"})" radius-entries))
      "commas and an unlisted value are not a str"))

(deftest str-in-branch
  (is (= [[:margin "(str size \" 0\")"]]
         (joins "(defclass tone [on? size] {:margin (if on? (str size \" 0\") 0)})"))
      "result of a branch is read"))

(deftest str-in-props
  (is (empty? (joins "(defn view [size] [:div {:margin (str size \" 0\") :style {:margin (str size \" 0\")}}])" entries))
      "props need str since Garden does not read them"))

(deftest str-in-shared-style
  (is (empty? (joins "(def row {:margin (str size \" 0\")}) (defclass tone [] row)"))
      "shared style can also go to a props map"))

(deftest str-with-listed-tokens
  (is (= [[] [[:border-radius "(str tokens/radius-4 \" \" tokens/radius-4)"]]]
         (let [source "(defclass tone [] {:border-radius (str tokens/radius-4 \" \" tokens/radius-4)})"]
           [(findings source radius-entries) (joins source radius-entries)]))
      "listed tokens joined with str are reported only for the join"))

(deftest str-baseline-identity
  (is (= {:rule :str-joined-value
          :file "app/core.cljs"
          :name "tone"
          :selector [":a"]
          :property :margin
          :value "(str size \" 0\")"}
         (->> (results-by-rule "(defclass tone [size] [:a {:margin (str size\n \" 0\")}])" [])
              :str-joined-value
              first
              (#(assoc % :file "app/core.cljs"))
              (baseline/issue->identity :str-joined-value)))
      "identity holds the declaration selector property and value"))

(deftest map-config-with-entries
  (is (= [["0.5" "Use an app.tokens/opacity-* token."]]
         (mapv (juxt :value :hint) (findings "(defclass tone [] {:opacity 0.5})" {:entries entries})))
      "map form reads its entries"))

(deftest str-joined-for-listed-properties
  (is (= [[:border-radius "(str size \" 0\")"]]
         (joins "(defclass tone [size] {:border-radius (str size \" 0\") :border (str size \" solid\")})"
                {:str-joined-value {:properties #{:border-radius}}}))
      "only the listed properties are checked"))

(deftest str-joined-option-with-unknown-key-stops-run
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #":str-joined-value has unknown keys :level"
                        (style-values/make-group {:str-joined-value {:level :error}}))
      "unknown key is named in the error"))

(deftest str-joined-option-not-map-stops-run
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #":str-joined-value must be a map"
                        (style-values/make-group {:str-joined-value #{:margin}}))
      "malformed option is named in the error"))

(deftest str-joined-properties-that-take-commas-stop-run
  (doseq [properties [#{:font-family} #{:margin :font-family} #{} [:margin]]]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #":properties must be a non-empty set of properties that take spaces"
                          (style-values/make-group {:str-joined-value {:properties properties}}))
        (str "malformed properties stop run: " properties))))

(def ^:private focus-entries
  '[{:properties #{:box-shadow}
     :allow #{app.tokens/shadow-s}
     :allow-under {#{:&:focus :&:focus-visible} #{"none"}}
     :message "Use an app.tokens/shadow-* token."}])

(defn- focus-values [source] (found-values source focus-entries))

(deftest allow-under-focus-reset
  (is (empty? (focus-values "(defclass field [] [:& [:&:focus-visible {:box-shadow :none}]])"))
      "value is allowed below a listed selector"))

(deftest allow-under-elsewhere
  (is (= [":none"] (focus-values "(defclass field [] {:box-shadow :none})"))
      "value is not allowed outside the listed selectors"))

(deftest allow-under-deeper-selector
  (is (empty? (focus-values "(defclass field [] [:&:focus [:svg {:box-shadow \"none\"}]])"))
      "value is allowed at any depth below a listed selector"))

(deftest allow-under-string-selector
  (is (empty? (focus-values "(defclass field [] [\"&:focus\" {:box-shadow :none}])"))
      "string selector matches by its text"))

(deftest allow-under-selector-list
  (is (= [":none"] (focus-values "(defclass field [] [:&:focus :&:hover {:box-shadow :none}])"))
      "head with a selector that is not listed does not match"))

(deftest allow-under-other-value
  (is (= ["\"0 0 2px red\""] (focus-values "(defclass field [] [:&:focus {:box-shadow \"0 0 2px red\"}])"))
      "only the listed values are allowed below the selector"))

(deftest allow-under-call-head
  (is (= [":none"] (focus-values "(defclass field [] [(focus-selector) {:box-shadow :none}])"))
      "head that is not a keyword or a string does not match"))

(deftest allow-under-variable-set-below-read-outside
  (is (= [":none"] (focus-values "(defclass field [] [:&:focus {:--ring :none}] {:box-shadow \"var(--ring)\"})"))
      "variable is checked below the selectors where it is read"))

(deftest allow-under-variable-read-below
  (is (empty? (focus-values "(defclass field [] {:--ring :none} [:&:focus {:box-shadow \"var(--ring)\"}])"))
      "variable read below a listed selector gets its values"))

(deftest allow-under-variable-read-below-and-outside
  (is (= [":none"] (focus-values "(defclass field [] {:--ring :none} [:&:focus {:box-shadow \"var(--ring)\"}]) (defclass card [] {:box-shadow \"var(--ring)\"})"))
      "read outside the selector still reports the value"))

(deftest allow-under-def-read-below
  (is (empty? (focus-values "(def ring :none) (defclass field [] [:&:focus {:box-shadow ring}])"))
      "def read below a listed selector gets its values"))

(deftest allow-under-hiccup-tag-and-prop
  (is (= [":none"]
         (found-values "(defn view [] [:div {:style {:box-shadow :none}}])"
                       (assoc-in focus-entries [0 :allow-under] {#{:div} #{"none"}
                                                                 #{:style} #{"none"}})))
      "tags and props are not selectors"))

(deftest allow-under-head-with-branch
  (is (= [":none"] (focus-values "(defclass field [p] [:&:focus (if p :&:hover :&:active) (merge {:box-shadow :none})])"))
      "head with a branch names no selector"))

(deftest allow-under-head-with-metadata
  (is (= [":none"] (focus-values "(defclass field [] [:&:focus ^:private other {:box-shadow :none}])"))
      "head with metadata names no selector"))

(deftest allow-under-auto-resolved-keyword
  (is (= [":none"] (found-values "(defclass field [] [::focus {:box-shadow :none}])"
                                 (assoc-in focus-entries [0 :allow-under] {#{"focus"} #{"none"}})))
      "keyword with a namespace is not a selector"))

(deftest allow-under-equal-selector-sets
  (is (empty? (found-values "(defclass field [] [:&:focus {:box-shadow :none} [:a {:box-shadow :initial}]])"
                            (assoc-in focus-entries [0 :allow-under] {#{:&:focus} #{"none"}
                                                                      #{"&:focus"} #{"initial"}})))
      "values of equal selector sets add up"))

(deftest allow-under-qualified-selector-config
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #":allow-under must be"
                        (style-values/make-group (assoc-in focus-entries [0 :allow-under] {#{:app/focus} #{"none"}})))
      "invalid config is reported"))

(deftest allow-under-empty-values
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #":allow-under must be"
                        (style-values/make-group (assoc-in focus-entries [0 :allow-under] {#{:&:focus} #{}})))
      "invalid config is reported"))

(deftest allow-under-must-be-map
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #":allow-under must be"
                        (style-values/make-group (assoc-in focus-entries [0 :allow-under] [#{:&:focus} #{"none"}])))
      "invalid config is reported"))

(deftest allow-under-selectors-must-be-keywords-or-strings
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #":allow-under must be"
                        (style-values/make-group (assoc-in focus-entries [0 :allow-under] {#{'focus} #{"none"}})))
      "invalid config is reported"))

(deftest allow-under-values-must-be-allowed-values
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #":allow-under must be"
                        (style-values/make-group (assoc-in focus-entries [0 :allow-under] {#{:&:focus} #{:none}})))
      "invalid config is reported"))

(deftest allow-under-empty-sets
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #":allow-under must be"
                        (style-values/make-group (assoc-in focus-entries [0 :allow-under] {#{} #{"none"}})))
      "invalid config is reported"))

(deftest allow-under-number
  (is (empty? (found-values "(defclass field [] [:&:focus {:box-shadow 0}])" (assoc-in focus-entries [0 :allow-under] {#{:&:focus} #{0}})))
      "number in the config matches the written number"))

(deftest allow-under-aliased-token
  (is (empty? (found-values "(def ring app.tokens/shadow-none) (defclass field [] [:&:focus {:box-shadow app.core/ring}])"
                            (assoc-in focus-entries [0 :allow-under] {#{:&:focus} #{'app.tokens/shadow-none}})))
      "def of a token allowed below the selector passes"))

(deftest allow-under-head-with-call
  (is (= [":none"] (focus-values "(defclass field [] [:&:focus (other/selector) {:box-shadow :none}])"))
      "head with a form that is not a keyword or a string does not match"))

(deftest allow-under-must-not-be-empty
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #":allow-under must be"
                        (style-values/make-group (assoc-in focus-entries [0 :allow-under] {})))
      "invalid config is reported"))

(deftest allow-under-empty-head
  (is (= [":none"] (focus-values "(defclass field [] [{:box-shadow :none}])"))
      "head without a selector does not match"))

(deftest str-joined-finding-keys
  (is (= [#{:type :kw :top-level :selector :value :form :file :row :col :tier}]
         (->> (results-by-rule "(defclass tone [size] [:&:focus {:padding (str size \"px 4px\")}])" [])
              :str-joined-value
              (mapv (comp set keys))))
      "finding holds no reading state"))

(deftest allow-under-changed-vector
  (is (= [":none" ":none" ":none"]
         (concat (focus-values "(defclass field [] (assoc [:&:focus {:box-shadow :none}] 0 :&:hover))")
                 (focus-values "(defclass field [] (-> [:&:focus {:box-shadow :none}] (assoc 0 :&:hover)))")
                 (focus-values "(defclass field [p] (cond-> [:&:focus {:box-shadow :none}] p (assoc 0 :&:hover)))")))
      "vector that a call changes names no selector"))

(deftest allow-under-vector-inside-changed-vector
  (is (= [":none"] (focus-values "(defclass field [] (assoc [:& [:&:focus {:box-shadow :none}]] 1 [:&:hover]))"))
      "call can replace a nested vector too"))

(deftest allow-under-changed-map-below-focus
  (is (empty? (focus-values "(defclass field [] [:&:focus [:& (assoc {:box-shadow :none} :color :red)]])"))
      "selector above the call still counts"))

(deftest allow-under-shared-style
  (is (= [["rule" ":none"]] (mapv (juxt :top-level :value) (findings "(def rule [:&:focus {:box-shadow :none}]) (defclass field [] (assoc rule 0 :&:hover))" focus-entries)))
      "vector of a def names no selector, since a use can change it"))

(deftest allow-under-threaded-step
  (is (= [":none" ":none"]
         (concat (focus-values "(defclass field [] (-> {} (merge [:&:focus {:box-shadow :none}]) :&:focus))")
                 (focus-values "(defclass field [p] (cond-> {} p (merge [:&:focus {:box-shadow :none}])))")))
      "vector in a threaded step names no selector"))

(deftest allow-under-merge-argument
  (is (= [":none" ":none"]
         (concat (focus-values "(defclass field [] (merge {} [:&:focus {:box-shadow :none}]))")
                 (focus-values "(defclass field [] (reagent.core/merge-props {} [:&:focus {:box-shadow :none}]))")))
      "vector that merge reads as an entry names no selector"))

(deftest allow-under-list-argument
  (is (empty? (focus-values "(defclass field [] (list [:&:focus {:box-shadow :none}]))"))
      "block in a list keeps its selector"))

(def ^:private inset-entries
  '[{:properties #{:box-shadow}
     :allow #{"none" app.tokens/shadow-s}
     :skip-parts #{"inset"}
     :message "Use an app.tokens/shadow-* token."}])

(defn- inset-values [source] (found-values source inset-entries))

(deftest skip-parts-string
  (is (empty? (inset-values "(defclass ring [] {:box-shadow \"inset 0 0 0 1px red\"})"))
      "value with a listed word is left alone"))

(deftest skip-parts-any-case
  (is (empty? (found-values "(defclass ring [] {:box-shadow \"INSET 0 0 0 1px red\"})"
                            (assoc-in inset-entries [0 :skip-parts] #{"Inset"})))
      "word matches in any case"))

(deftest skip-parts-word-inside-part
  (is (= ["\"0 0 0 1px insetish\""] (inset-values "(defclass ring [] {:box-shadow \"0 0 0 1px insetish\"})"))
      "word must be a whole part"))

(deftest skip-parts-str-call
  (is (= ["(str \"inset 0 0 0 1px \" tokens/ink)"] (inset-values "(defclass ring [] {:box-shadow (str \"inset 0 0 0 1px \" tokens/ink)})"))
      "str call is not a written value, since a token can hold any text"))

(deftest skip-parts-garden-vector
  (is (empty? (inset-values "(defclass ring [] {:box-shadow [[:inset 0 0 0 \"1px\" \"red\"]]})"))
      "element of a Garden vector counts"))

(deftest skip-parts-later-layer
  (is (empty? (inset-values "(defclass ring [] {:box-shadow \"0 0 2px red, inset 0 0 0 1px red\"})"))
      "word in any layer leaves the value alone"))

(deftest skip-parts-after-garden-comma
  (is (empty? (inset-values "(defclass ring [] {:box-shadow [[0 0 \"red\"] [:inset 0 0 \"red\"]]})"))
      "word right after a Garden comma is a part"))

(deftest skip-parts-variable-not-followed
  (is (empty? (inset-values "(defclass ring [] {:--ring \"red\" :box-shadow \"inset 0 0 0 1px var(--ring)\"})"))
      "variable of a skipped value is not followed"))

(deftest skip-parts-variable-value
  (is (empty? (inset-values "(defclass ring [] {:--ring \"inset 0 0 0 1px red\" :box-shadow \"var(--ring)\"})"))
      "value of a variable with a listed word is left alone"))

(deftest skip-parts-one-branch
  (is (= ["\"0 2px 4px red\""]
         (inset-values "(defclass ring [p] {:box-shadow (if p \"inset 0 0 1px red\" \"0 2px 4px red\")})"))
      "other branch is still checked"))

(deftest skip-parts-keeps-comma-check
  (is (= [["[\"inset\" 0]"]]
         (->> [{:properties #{:padding}
                :allow #{0}
                :skip-parts #{"inset"}
                :message "Use a spacing token."}]
              (results-by-rule "(defclass ring [] {:padding [\"inset\" 0]})")
              :comma-joined-value
              (mapv (juxt :value))))
      "comma rule does not read the list"))

(deftest skip-parts-must-be-words
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #":skip-parts must be"
                        (style-values/make-group (assoc-in inset-entries [0 :skip-parts] #{"inset 0"})))
      "invalid config is reported"))

(deftest skip-parts-must-be-strings
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #":skip-parts must be"
                        (style-values/make-group (assoc-in inset-entries [0 :skip-parts] #{:inset})))
      "invalid config is reported"))

(deftest skip-parts-must-not-be-empty
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #":skip-parts must be"
                        (style-values/make-group (assoc-in inset-entries [0 :skip-parts] #{})))
      "invalid config is reported"))

(deftest skip-parts-must-be-set
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #":skip-parts must be"
                        (style-values/make-group (assoc-in inset-entries [0 :skip-parts] ["inset"])))
      "invalid config is reported"))

(deftest skip-parts-word-inside-parentheses
  (is (= ["\"var(--x, 0 inset 0)\"" "\"blur(0 inset 0)\""]
         (concat (inset-values "(defclass ring [] {:box-shadow \"var(--x, 0 inset 0)\"})")
                 (inset-values "(defclass ring [] {:box-shadow \"blur(0 inset 0)\"})")))
      "word inside parentheses is not a part"))

(deftest skip-parts-word-inside-quotes
  (is (= ["\"'x inset y'\""] (inset-values "(defclass ring [] {:box-shadow \"'x inset y'\"})"))
      "word inside quotes is not a part"))

(deftest skip-parts-word-after-literal-comma
  (is (= ["\"0 0 red,inset 0 0 blue\""] (inset-values "(defclass ring [] {:box-shadow \"0 0 red,inset 0 0 blue\"})"))
      "word joined to a comma is not a part"))

(deftest skip-parts-def-value
  (is (empty? (inset-values "(def ring \"inset 0 0 red\") (defclass chip [] {:box-shadow ring})"))
      "value of a def with a listed word is left alone"))

(deftest skip-parts-variable-not-followed-when-rest-allowed
  (is (empty? (found-values "(defclass ring [] {:--ring \"red\" :box-shadow \"inset var(--ring)\"})"
                            (assoc-in inset-entries [0 :allow] #{"inset"})))
      "variable of a skipped value is not followed although no part is raw"))

(deftest skip-parts-in-any-locale
  (let [default (java.util.Locale/getDefault)]
    (try
      (java.util.Locale/setDefault (java.util.Locale/forLanguageTag "tr"))
      (is (empty? (inset-values "(defclass ring [] {:box-shadow \"INSET 0 0 red\"})"))
          "case is matched the same way in every locale")
      (finally (java.util.Locale/setDefault default)))))

(deftest skip-parts-must-not-hold-unicode-space
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #":skip-parts must be"
                        (style-values/make-group (assoc-in inset-entries [0 :skip-parts] #{"a\u2003b"})))
      "invalid config is reported"))

(deftest skip-parts-must-not-be-blank
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #":skip-parts must be"
                        (style-values/make-group (assoc-in inset-entries [0 :skip-parts] #{""})))
      "invalid config is reported"))

(deftest skip-parts-must-not-hold-comma-or-parenthesis
  (is (= [true true true]
         (for [word ["a,b" "a(" "b)"]]
           (try (style-values/make-group (assoc-in inset-entries [0 :skip-parts] #{word}))
                false
                (catch clojure.lang.ExceptionInfo e
                  (str/includes? (ex-message e) ":skip-parts must be")))))
      "invalid config is reported"))

(deftest skip-parts-branch-with-local
  (is (= ["[[(if ring? :inset offset) 0 \"red\"]]"]
         (inset-values "(defclass ring [ring? offset] {:box-shadow [[(if ring? :inset offset) 0 \"red\"]]})"))
      "branch that is not known keeps the value checked"))

(deftest skip-parts-unknown-form
  (is (= ["(str (str \"var(--shadow,\") \" inset 0 0 red)\")"]
         (inset-values "(defclass ring [] {:box-shadow (str (str \"var(--shadow,\") \" inset 0 0 red)\")})"))
      "form whose text is not known keeps the value checked"))

(deftest skip-parts-css-comment
  (is (= ["\"0 2px 4px red /* inset */\""] (inset-values "(defclass ring [] {:box-shadow \"0 2px 4px red /* inset */\"})"))
      "word in a CSS comment is not a part"))

(deftest skip-parts-escape
  (is (= ["\"\\\\41 inset\""] (inset-values "(defclass ring [] {:box-shadow \"\\\\41 inset\"})"))
      "escape can join the next part"))

(deftest unknown-branch-in-vector-adds-no-finding
  (is (= ["[[(if p \"5px\" size) 0]]"]
         (found-values "(defclass corner [p size] {:border-radius [[(if p \"5px\" size) 0]]})"
                       [{:properties #{:border-radius}
                         :allow #{0}
                         :message "Use a radius token."}]))
      "known branch is still reported once"))

(deftest skip-parts-conditional-element
  (is (= ["[[(when p :inset) 0 0 \"red\"]]"] (inset-values "(defclass ring [p] {:box-shadow [[(when p :inset) 0 0 \"red\"]]})"))
      "vector with a branch is not a written value"))

(deftest skip-parts-symbol-in-vector
  (is (= ["[[:inset offset 0 \"red\"]]"] (inset-values "(defclass ring [offset] {:box-shadow [[:inset offset 0 \"red\"]]})"))
      "vector with a symbol is not a written value"))

(deftest skip-parts-keyword-value
  (is (empty? (found-values "(defclass ring [] {:box-shadow :inset})" (assoc-in inset-entries [0 :allow] #{})))
      "keyword is a written value"))

(deftest skip-parts-number-in-vector
  (is (empty? (inset-values "(defclass ring [] {:box-shadow [[:inset 0 0 0 1 \"red\"]]})"))
      "vector of strings, keywords and numbers is a written value"))

(deftest vector-with-unknown-branch-matches-whole-value
  (is (empty? (found-values "(defclass pad [p x] {:--gap \"0\" :padding [[(if p 0 x) \"2px\" \"var(--gap)\"]]})"
                            [{:properties #{:padding}
                              :allow #{"0 2px var(--gap)" 0}
                              :message "Use a spacing token."}]))
      "branch that is not known adds no rendering"))

(deftest skip-parts-important-in-vector
  (is (= ["[[\"inset!important\" 0 \"red\"]]"] (inset-values "(defclass ring [] {:box-shadow [[\"inset!important\" 0 \"red\"]]})"))
      "word joined to !important is not a part"))

(deftest skip-parts-unicode-space
  (is (= ["\"0 0 red\u1680inset\""] (inset-values "(defclass ring [] {:box-shadow \"0 0 red\u1680inset\"})"))
      "space outside ASCII is part of a name in CSS"))

(deftest skip-parts-keyword-with-important
  (is (= ["[[:inset!important 0 \"red\"]]"] (inset-values "(defclass ring [] {:box-shadow [[:inset!important 0 \"red\"]]})"))
      "keyword joined to !important is not a part"))

(deftest skip-parts-control-characters
  (is (= ["\"0 inset\u0000 red\"" "\"0 red\u000Binset 0\""]
         (concat (inset-values "(defclass ring [] {:box-shadow \"0 inset\u0000 red\"})")
                 (inset-values "(defclass ring [] {:box-shadow \"0 red\u000Binset 0\"})")))
      "value with a control character stays checked"))

(deftest skip-parts-tab-stays-checked
  (is (= ["\"inset\t0 0 red\""] (inset-values "(defclass ring [] {:box-shadow \"inset\t0 0 red\"})"))
      "only plain spaces separate parts of a skipped value"))

(def ^:private namespace-entries
  '[{:properties #{:box-shadow}
     :allow #{"none" app.button-theme/*}
     :message "Use a shadow token."}])

(defn- namespace-values [source] (found-values source namespace-entries))

(deftest namespace-allow-token
  (is (empty? (namespace-values "(defclass ring [] {:box-shadow app.button-theme/primary-shadow})"))
      "token of a listed namespace is allowed"))

(deftest namespace-allow-other-namespace
  (is (= ["app.button-theme.dark/shadow" "tokens/shadow"]
         (namespace-values "(defclass ring [] {:box-shadow app.button-theme.dark/shadow}) (defclass b [] {:box-shadow tokens/shadow})"))
      "token of another namespace, also a child namespace, is reported"))

(deftest namespace-allow-raw-value
  (is (= ["\"0 0 4px red\""] (namespace-values "(defclass ring [] {:box-shadow \"0 0 4px red\"})"))
      "raw value is still reported"))

(deftest namespace-allow-alias
  (is (empty? (->> {"app/button_theme.cljs" "(ns app.button-theme) (def primary-shadow \"0 0 4px red\")"
                    "app/parts.cljs" "(ns app.parts (:require [app.button-theme :as theme])) (def ring theme/primary-shadow)"
                    "app/a.cljs" "(ns app.a (:require [app.parts :as parts] [spade.core :refer [defclass]])) (defclass tone [] {:box-shadow parts/ring})"}
                   (temp-project/run-group (style-values/make-group namespace-entries))
                   :results
                   :unlisted-style-value))
      "def of a token of a listed namespace is allowed"))

(deftest namespace-allow-under
  (is (= ["app.button-theme/ring"]
         (found-values "(defclass ring [] {:box-shadow app.button-theme/ring} [:&:focus {:box-shadow app.button-theme/ring}])"
                       '[{:properties #{:box-shadow}
                          :allow #{"none"}
                          :allow-under {#{:&:focus} #{app.button-theme/*}}
                          :message "Use a shadow token."}]))
      "namespace listed under a selector allows its tokens only there"))

(deftest namespace-allow-bare-token
  (is (empty? (namespace-values "(ns app.button-theme (:require [spade.core :refer [defclass]])) (def primary-shadow \"0 0 4px red\") (defclass ring [] {:box-shadow primary-shadow})"))
      "token without a namespace in its own listed namespace is not followed"))

(deftest alias-with-second-def-is-ambiguous
  (is (= [["faded" [] "app.parts/dim"]]
         (->> {"app/parts.cljs" "(ns app.parts) (def dim app.tokens/opacity-50)"
               "lib/parts.cljs" "(ns app.parts) (def dim 0.3)"
               "app/a.cljs" "(ns app.a (:require [spade.core :refer [defclass]])) (defclass faded [] {:opacity app.parts/dim})"}
              project-values))
      "name with another def is not an alias of a listed token"))

(deftest namespace-allow-file-without-ns-form
  (is (= ["0.3"]
         (->> {"app/a.cljs" "(def dim 0.3) (spade.core/defclass faded [] {:opacity dim})"}
              (temp-project/run-group (style-values/make-group '[{:properties #{:opacity}
                                                                  :allow #{unknown/*}
                                                                  :message "Use an opacity token."}]))
              :results
              :unlisted-style-value
              (mapv :value)))
      "def of a file without an ns form is still checked"))

(deftest alias-with-two-defs-in-other-file-is-ambiguous
  (is (= [["faded" [] "app.parts/dim"]]
         (project-values {"app/parts.cljs" "(ns app.parts) (def dim app.tokens/opacity-50)"
                          "lib/parts.cljs" "(ns app.parts) (def dim 0.3) (def dim 0.4)"
                          "app/a.cljs" "(ns app.a (:require [spade.core :refer [defclass]])) (defclass faded [] {:opacity app.parts/dim})"}))
      "name with two defs in one file is not an alias of a listed token"))

(deftest same-alias-in-two-files
  (is (empty? (project-values {"app/parts.cljs" "(ns app.parts) (def dim app.tokens/opacity-50)"
                               "lib/parts.cljs" "(ns app.parts) (def dim app.tokens/opacity-50)"
                               "app/a.cljs" "(ns app.a (:require [spade.core :refer [defclass]])) (defclass faded [] {:opacity app.parts/dim})"}))
      "defs that name the same listed token pass"))

(deftest bare-name-with-two-defs-in-other-file-is-not-followed
  (is (empty? (project-values {"app/a.cljs" "(ns app.a (:require [spade.core :refer [defclass]])) (def dim 0.3) (defclass faded [] {:opacity dim})"
                               "lib/a.cljs" "(ns app.a) (def dim 1) (def dim 0)"}))
      "name with two defs in one file is ambiguous across the run"))

(deftest alias-with-form-def-is-ambiguous
  (is (= [["faded" [] "app.parts/dim"]]
         (project-values {"app/parts.cljs" "(ns app.parts) (def dim app.tokens/opacity-50)"
                          "lib/parts.cljs" "(ns app.parts) (def dim (if enabled? 0.3 0.4))"
                          "app/a.cljs" "(ns app.a (:require [spade.core :refer [defclass]])) (defclass faded [] {:opacity app.parts/dim})"}))
      "name with a def of a form is not an alias of a listed token"))
