(ns cljs-patrol.core-test
  (:require
   [cljs-patrol.baseline :as baseline]
   [cljs-patrol.core :as core]
   [cljs-patrol.disk :as disk]
   [cljs-patrol.group :as group]
   [cljs-patrol.groups.a11y :as a11y]
   [cljs-patrol.groups.re-frame :as re-frame]
   [cljs-patrol.groups.spade :as spade]
   [cljs-patrol.groups.tests :as tests]
   [cljs-patrol.memory-fs :as memory-fs]
   [cljs-patrol.reporters.html :as html]
   [cljs-patrol.severity :as severity]
   [cljs-patrol.temp-dir :as temp-dir]
   [cljs-patrol.temp-project :as temp-project]
   [clojure.edn :as edn]
   [clojure.string :as str]
   [clojure.test :refer [deftest is testing]]
   [clojure.tools.cli :as cli])
  (:import
   (java.nio.file
    Files
    FileSystems
    LinkOption)))

(def ^:private filter-groups #'core/filter-groups)
(def ^:private filter-run-results #'core/filter-run-results)
(def ^:private assemble-groups #'core/assemble-groups)
(def ^:private default-groups (assemble-groups {} false))

(deftest filter-run-results-test
  (let [item-a {:kw :a/sub
                :file "src/a.cljs"
                :row 1}
        item-b {:kw :b/sub
                :file "src/b.cljs"
                :row 1}
        run-results [{:source-dir (disk/path "src")
                      :group-results [{:unused-subs [item-a item-b]
                                       :unused-events []}]}]]
    (testing "filters items to requested files only"
      (let [result (filter-run-results run-results (FileSystems/getDefault) ["" (str (disk/path "src/a.cljs"))])
            subs (get-in result [0 :group-results 0 :unused-subs])]
        (is (= 1 (count subs)))
        (is (= "src/a.cljs" (:file (first subs))))))

    (testing "empty result when no files match"
      (let [result (filter-run-results run-results
                                       (FileSystems/getDefault)
                                       [(str (.toAbsolutePath (disk/path "src/other.cljs")))])
            subs (get-in result [0 :group-results 0 :unused-subs])]
        (is (empty? subs))))))

(deftest filter-groups-test
  (testing "no filters returns all groups"
    (is (= 15 (count (filter-groups default-groups {})))))

  (testing "--only selects specific group"
    (let [groups (filter-groups default-groups {:only #{:re-frame}})]
      (is (= 1 (count groups)))
      (is (= :re-frame (group/group-id (first groups))))))

  (testing "--disable removes specific group"
    (let [groups (filter-groups default-groups {:disable #{:spade}})]
      (is (= 14 (count groups)))
      (is (= #{:re-frame :reagent :typography :focus-ring :forbid-props :a11y :docstrings :css-order :tests
               :react-testing-library-cljs :layout :idioms :comments :colors}
             (->> groups
                  (map group/group-id)
                  set)))))

  (testing "--only takes precedence over --disable"
    (let [groups (filter-groups default-groups {:only #{:re-frame}
                                                :disable #{:re-frame}})]
      (is (= 1 (count groups)))
      (is (= :re-frame (group/group-id (first groups)))))))

(def ^:private fixture-dir "test-projects/re-frame-spade-app/src/webapp")

(deftest baseline-write-integration-test
  (let [enabled-groups [re-frame/group spade/group]
        run-results [(core/run (disk/typed-path fixture-dir) enabled-groups)]
        identities (baseline/collect-identities run-results)]
    (with-open [file-system (memory-fs/unix)]
      (let [path (memory-fs/path file-system "/work/missing/baseline.edn")]
        (baseline/write-baseline path identities)
        (is (Files/isRegularFile path (make-array LinkOption 0))
            "baseline file created")
        (let [{:keys [ok]} (baseline/read-baseline (memory-fs/typed path))]
          (is (set? ok)
              "reads back as a set")
          (is (pos? (count ok))
              "contains issues from fixture project")
          (is (every? :rule ok)
              "every identity has a :rule"))))))

(defn- capture-exit
  "Call `f`, and give {:exit the code it exits with, :out what it prints, :err what it prints on stderr}.

  The exit throws instead of stopping the JVM. Each exit of `-main` goes through `exit!`."
  [f]
  (let [exit (atom nil)
        err (java.io.StringWriter.)
        out (with-out-str
              (binding [*err* err]
                (with-redefs [core/exit! (fn [_ code]
                                           (reset! exit code)
                                           (throw (ex-info "exit" {})))]
                  (try
                    (f)
                    (catch clojure.lang.ExceptionInfo _
                      nil)))))]
    {:err (str err)
     :exit @exit
     :out out}))

(defn- run-main [& args]
  (capture-exit #(apply core/-main args)))

(deftest higher-order-weight-option-parsed
  (doseq [weight [1 2 Long/MAX_VALUE]]
    (let [{:keys [options errors]} (cli/parse-opts ["--higher-order-weight" (str weight)] core/cli-options)]
      (is (nil? errors)
          "positive integer parses without errors")
      (is (= weight (:higher-order-weight options))
          "option stores parsed integer"))))

(defn- run-weight-project [config args]
  (temp-dir/with-dir "cljs-patrol-higher-order-weight"
    (fn [dir]
      (disk/write! (disk/path dir "calls.cljs") "(ns app.calls) (distinct (map :country rows))")
      (with-redefs [baseline/read-config (constantly config)]
        (apply run-main (concat ["--only" "idioms" "--output" "edn"] args [(str dir)]))))))

(deftest higher-order-weight-option-overrides-config
  (doseq [[configured supplied min-calls expected] [[1 "2" 3 1] [2 "1" 3 0] [1 "2" 4 0]]]
    (let [{:keys [exit out]} (run-weight-project {:idioms {:higher-order-weight configured
                                                           :min-calls min-calls}}
                                                 ["--higher-order-weight" supplied])
          findings (get-in (edn/read-string out) [:results :idioms :nested-call-chain])]
      (is (= 0 exit)
          "valid override completes analysis")
      (is (= expected (count findings))
          "cli weight replaces configured weight and preserves other idioms settings"))))

(deftest higher-order-weight-option-replaces-non-map-idioms-setting
  (let [{:keys [exit out]} (run-weight-project {:idioms false} ["--higher-order-weight" "2"])
        findings (get-in (edn/read-string out) [:results :idioms :nested-call-chain])]
    (is (= 0 exit)
        "non-map idioms setting does not stop analysis")
    (is (= 1 (count findings))
        "cli weight applies over non-map idioms setting")))

(deftest higher-order-weight-option-rejects-invalid-value
  (doseq [value ["0" "-2" "abc" "1.5" "" "99999999999999999999"]]
    (let [{:keys [exit out err]} (run-main "--higher-order-weight" value "missing-source")]
      (is (= 1 exit)
          "invalid weight exits with usage error")
      (is (= (str "Failed to validate \"--higher-order-weight " value "\": Must be a positive integer\n") out)
          "usage error names option and required value")
      (is (empty? err)
          "invalid weight is rejected before analysis"))))

(deftest absent-higher-order-weight-option-keeps-config
  (let [{:keys [exit out]} (run-weight-project {:idioms {:higher-order-weight 2}} [])]
    (is (= 0 exit)
        "analysis completes without cli weight")
    (is (= 1 (-> out edn/read-string (get-in [:results :idioms :nested-call-chain]) count))
        "absent option preserves configured weight")))

(def ^:private styles-source
  "(ns styles (:require [spade.core :refer [defclass]]))
(defclass unused [] {:color :red})
(defclass broken [] {:&:hover {:color :blue}})")

(defn- with-styles-project [f]
  (temp-dir/with-dir "cljs-patrol-disabled-rules"
    (fn [dir]
      (let [src (str dir "/src")
            file (disk/path src "styles.cljs")]
        (disk/write! file styles-source)
        (f src file)))))

(deftest disable-rules-cli-flag
  (with-styles-project
    (fn [src _]
      (let [{:keys [exit out]} (run-main "--only" "spade" "--disable-rules" "unused-styles,pseudo-in-main-map"
                                         "--output" "edn" src)
            report (edn/read-string out)]
        (is (= 0 exit)
            "disabled findings do not fail run")
        (is (= 0 (:blocking-count report) (:warning-count report))
            "disabled findings are not counted")
        (is (not-any? (get-in report [:results :spade]) [:unused-styles :pseudo-in-main-map])
            "comma separated rules are absent from reported results")))))

(deftest empty-disable-rules-flag-clears-configured-rules
  (let [{:keys [options errors]} (cli/parse-opts ["--disable-rules="] core/cli-options)]
    (is (nil? errors)
        "empty flag parses")
    (is (= #{} (:disabled-rules options))
        "empty flag gives empty set")
    (is (= #{} (:disabled-rules (baseline/merge-config {:disabled-rules #{:unused-styles}} options)))
        "empty flag replaces configured rules")))

(deftest unknown-disabled-rule-is-error
  (let [{:keys [exit out err]} (run-main "--only" "a11y" "--disable-rules" "unused-style" "missing-source")]
    (is (= 1 exit)
        "unknown rule exits with error")
    (is (str/includes? out "Unknown disabled rule ids: unused-style")
        "error names unknown rule")
    (is (str/includes? out "Known rule ids:")
        "error introduces known ids")
    (is (str/includes? out "unused-styles")
        "known ids include rules outside selected group")
    (is (empty? err)
        "invalid rule is rejected before analysis")))

(deftest disabled-rule-keeps-sibling-rule-running
  (with-styles-project
    (fn [src _]
      (let [{:keys [exit out]} (run-main "--only" "spade" "--disable-rules" "unused-styles" "--output" "edn" src)
            report (edn/read-string out)]
        (is (= 1 exit)
            "sibling bug still fails run")
        (is (= 1 (:blocking-count report))
            "only sibling finding counts")
        (is (nil? (get-in report [:results :spade :unused-styles]))
            "disabled rule has no reported findings")
        (is (= 1 (count (get-in report [:results :spade :pseudo-in-main-map])))
            "sibling rule keeps its finding")))))

(deftest disabled-rule-in-excluded-group-is-valid
  (with-styles-project
    (fn [src _]
      (doseq [selection [["--only" "a11y"] ["--disable" "spade"]]]
        (let [{:keys [exit out]} (apply run-main (concat selection ["--disable-rules" "unused-styles"
                                                                    "--output" "edn" src]))]
          (is (= 0 exit)
              "rule remains valid when group does not run")
          (is (not (contains? (:results (edn/read-string out)) :spade))
              "disabled rule does not enable its group"))))))

(deftest disabled-rule-does-not-fail-explicit-fail-on
  (with-styles-project
    (fn [src _]
      (let [{:keys [exit out]} (run-main "--only" "spade" "--disable-rules" "unused-styles"
                                         "--fail-on" "unused-styles" "--output" "edn" src)
            report (edn/read-string out)]
        (is (= 0 exit)
            "explicit fail-on cannot restore disabled findings")
        (is (= 0 (:blocking-count report))
            "disabled rule contributes no blocking count")
        (is (= 1 (:warning-count report))
            "sibling finding remains a warning")))))

(deftest baseline-write-omits-disabled-rule
  (with-styles-project
    (fn [src _]
      (let [{:keys [exit out]} (run-main "--only" "spade" "--disable-rules" "unused-styles" "--baseline-write" src)
            issues (:issues (edn/read-string (slurp (str src "/.cljs-patrol/baseline.edn"))))]
        (is (= 0 exit)
            "baseline write succeeds")
        (is (str/includes? out "Wrote baseline with 1 entries")
            "written count excludes disabled findings")
        (is (= [:pseudo-in-main-map] (mapv :rule issues))
            "baseline records only sibling finding")))))

(deftest baseline-compare-excludes-disabled-rule
  (with-styles-project
    (fn [src file]
      (is (= 0 (:exit (run-main "--only" "spade" "--baseline-write" src)))
          "initial baseline includes all rules")
      (doseq [source [styles-source (str/replace styles-source "defclass unused" "defclass another")]]
        (disk/write! file source)
        (let [{:keys [exit out]} (run-main "--only" "spade" "--disable-rules" "unused-styles"
                                           "--baseline" "--strict-baseline" "--output" "edn" src)
              report (edn/read-string out)]
          (is (= 0 exit (:exit-code report))
              "strict baseline ignores disabled rule")
          (is (= [] (:new-issues report) (:fixed-issues report))
              "disabled findings are neither new nor fixed")
          (is (= [:pseudo-in-main-map] (->> report
                                            :baseline-issues
                                            (mapv :rule)))
              "only sibling finding counts as present")
          (is (= 0 (:blocking-count report) (:warning-count report))
              "disabled findings add no baseline counts"))))))

(deftest baseline-compare-excludes-groups-that-did-not-run
  (with-styles-project
    (fn [src _]
      (is (= 0 (:exit (run-main "--only" "spade" "--baseline-write" src)))
          "initial baseline includes spade findings")
      (let [{:keys [exit out]} (run-main "--only" "a11y" "--baseline" "--strict-baseline" "--output" "edn" src)
            report (edn/read-string out)]
        (is (= 0 exit)
            "excluded group cannot fail strict baseline")
        (is (= [] (:new-issues report) (:fixed-issues report) (:baseline-issues report))
            "excluded group is outside baseline scope")))))

(deftest list-rules-marks-disabled-rules
  (let [{:keys [exit out]} (run-main "--only" "spade" "--disable-rules" "unused-styles" "--list-rules")
        lines (str/split-lines out)]
    (is (= 0 exit)
        "listing succeeds")
    (is (some #(and (str/includes? % ":unused-styles") (str/includes? % "[disabled]")) lines)
        "disabled rule is marked")
    (is (some #(and (str/includes? % ":pseudo-in-main-map") (not (str/includes? % "[disabled]"))) lines)
        "sibling rule stays enabled")))

(deftest disabled-info-only-rule-is-valid
  (let [{:keys [exit out]} (run-main "--only" "re-frame" "--disable-rules" "dynamic-sites" "--list-rules")]
    (is (= 0 exit)
        "info-only id is recognized")
    (is (re-find #":dynamic-sites[^\n]*\[disabled\]" out)
        "info-only rule is marked disabled")))

(deftest main-reports-missing-source-dirs-as-typed
  (is (= {:err ""
          :exit 1
          :out "Error: no such path: , a\u0000b, test-projects/no-such-app\n"}
         (run-main "" "test-projects/a11y-app/src" "a\u0000b" "test-projects/no-such-app" "test-projects/a11y-app/src/"))
      "empty, unaccepted and missing dirs are reported as typed, in order"))

(deftest main-tells-on-stderr-which-groups-read-clj
  (is (str/includes? (:err (run-main "--experimental-clj" "--only" "docstrings" "test-projects/clj-app"))
                     "Experimental: reading .clj files with docstrings.\n")
      "group that reads .clj is named")
  (is (str/includes? (:err (run-main "--experimental-clj" "--only" "a11y" "test-projects/clj-app"))
                     "WARN: --experimental-clj does nothing here.")
      "no group that reads .clj gives warning")
  (is (not (str/includes? (:err (run-main "--only" "docstrings" "test-projects/clj-app")) "Experimental"))
      "no notice without experimental mode"))

(deftest main-exits-through-exit-on-bad-arguments
  (is (= {:err ""
          :exit 1
          :out "Error: --allow-new only applies to --baseline-write.\n"}
         (run-main "--allow-new" "src"))
      "argument error exits 1")
  (doseq [[args code] [[["--help"] 0]
                       [["--jobs" "0" "src"] 1]
                       [["--baseline-write" "--baseline" "src"] 1]
                       [["--baseline-write" "--files" "a.cljs" "src"] 1]
                       [["--fail-on" "no-such-rule" "src"] 1]
                       [["--list-rules"] 0]
                       [["--only" "a11y"] 1]]]
    (is (= code (:exit (apply run-main args)))
        (str "exit code of " (pr-str args)))))

(defn- write-baseline-at
  "Run the baseline write of `-main` on `run-results` with the configured baseline path `configured`."
  [run-results sources configured allow-new]
  (capture-exit #(#'core/run-baseline-write! [a11y/group]
                                             run-results
                                             {:allow-new allow-new}
                                             (baseline/resolve-baseline-path configured (map :path sources))
                                             {})))

(defn- compare-baseline-at [run-results sources configured]
  (capture-exit #(#'core/run-baseline-compare! [a11y/group]
                                               run-results
                                               {:fail-on-rules #{}}
                                               sources
                                               (baseline/resolve-baseline-path configured (map :path sources))
                                               {})))

(deftest configured-baseline-path-prints-as-typed
  (with-open [file-system (memory-fs/unix)]
    (let [src (memory-fs/path file-system "/work/src")
          sources [(memory-fs/typed src)]
          configured "/work/./ci//baseline.edn"
          one-finding (fn []
                        (memory-fs/write! (.resolve src "a.cljs") "(ns a)\n(defn v [] [:img {:src \"x\"}])\n")
                        [(core/run (first sources) [a11y/group])])]
      (is (= {:err ""
              :exit 1
              :out (str "Error: Baseline file not found: " configured "\nRun --baseline-write first to create one.\n")}
             (compare-baseline-at (one-finding) sources configured))
          "missing file named as typed")
      (is (= {:err ""
              :exit 0
              :out (str "Wrote baseline with 1 entries to " configured "\n")}
             (write-baseline-at (one-finding) sources configured false))
          "write names file as typed")
      (memory-fs/write! (.resolve src "b.cljs") "(ns b)\n(defn w [] [:img {:src \"y\"}])\n")
      (is (str/includes? (:out (write-baseline-at [(core/run (first sources) [a11y/group])] sources configured false))
                         (str "\nRefusing to write " configured ": the findings above are not in it."))
          "refusal names file as typed")
      (is (= 1 (:exit (compare-baseline-at [(core/run (first sources) [a11y/group])] sources configured)))
          "compare reads file at typed path"))))

(defn- start-baseline-file
  "Run the start-up baseline check of `-main` with `opts`, and give {:err :exit :out} with :file, the baseline file it gives."
  [opts]
  (let [file (atom nil)]
    (assoc (capture-exit #(reset! file (#'core/start-baseline-file opts [(disk/typed-path "test-projects/a11y-app/src")])))
           :file @file)))

(deftest configured-baseline-path-that-names-no-file-stops-run-at-start
  (doseq [configured ["" "a\u0000b"]]
    (is (= {:err ""
            :exit 1
            :out (str "Error: Baseline file not found: " configured "\nRun --baseline-write first to create one.\n")
            :file nil}
           (start-baseline-file {:baseline true
                                 :baseline-path configured}))
        (str "compare gives not-found error for " (pr-str configured)))
    (is (= {:err ""
            :exit 1
            :out (str "Error: baseline path names no file: " (pr-str configured) "\n")
            :file nil}
           (start-baseline-file {:baseline-write true
                                 :baseline-path configured}))
        (str "write gives error for " (pr-str configured))))
  (is (= {:err ""
          :exit nil
          :out ""
          :file (disk/typed-path "test-projects/a11y-app/src/.cljs-patrol/baseline.edn")}
         (start-baseline-file {:baseline true}))
      "default baseline file of compare")
  (is (= {:err ""
          :exit nil
          :out ""
          :file {:path (disk/path "ci/b.edn")
                 :text "ci//b.edn"}}
         (start-baseline-file {:baseline-write true
                               :baseline-path "ci//b.edn"}))
      "configured baseline file of write")
  (is (= {:err ""
          :exit nil
          :out ""
          :file nil}
         (start-baseline-file {:baseline-path ""}))
      "run without baseline has no baseline file"))

(deftest console-findings-throw-on-nil-source-dir
  (is (thrown? NullPointerException
               (doall (core/console-findings [re-frame/group]
                                             [{:source-dir nil
                                               :group-results [{:deprecated-effects []}]}]
                                             (core/baseline-severity #{} #{}))))))

(deftest main-writes-baseline-under-first-source-dir-and-compares-with-it
  (let [dir (temp-dir/create-dir "cljs-patrol")
        src (str dir "/src")
        baseline-path (str src "/.cljs-patrol/baseline.edn")]
    (try
      (.mkdirs (java.io.File. src))
      (spit (str src "/a.cljs") "(ns a)\n(defn v [] [:img {:src \"x\"}])\n")
      (is (= {:err (str "Analyzing 1 files under " src " ...\n")
              :exit 0
              :out (str "Wrote baseline with 1 entries to " baseline-path "\n")}
             (run-main "--only" "a11y" "--baseline-write" src))
          "write exits 0 and names baseline beside first source dir")
      (is (= [{:rule :img-alt-missing
               :tag :img
               :file "a.cljs"
               :form "[:img {:src \"x\"}]"}]
             (:issues (edn/read-string (slurp baseline-path))))
          "key is relative to source dir")
      (is (= 0 (:exit (run-main "--only" "a11y" "--baseline" src)))
          "compare finds nothing new")
      (is (= 1 (:exit (run-main "--only" "a11y" src)))
          "run without baseline fails on finding")
      (finally
        (temp-dir/delete-dir! dir)))))

(deftest baseline-write-refusal-test
  (let [kept {:rule :unused-subs
              :key :app/kept}
        added {:rule :unused-subs
               :key :app/added}]
    (with-open [file-system (memory-fs/unix)]
      (let [path (memory-fs/path file-system "/work/baseline.edn")
            baseline-file (memory-fs/typed path)]
        (is (nil? (core/baseline-write-refusal baseline-file #{kept} false))
            "first write goes through")
        (baseline/write-baseline path #{kept})
        (is (nil? (core/baseline-write-refusal baseline-file #{kept} false))
            "unchanged findings go through")
        (is (nil? (core/baseline-write-refusal baseline-file #{} false))
            "fixed findings go through")
        (is (= {:added #{added}}
               (core/baseline-write-refusal baseline-file #{kept added} false))
            "added finding is refused")
        (is (nil? (core/baseline-write-refusal baseline-file #{kept added} true))
            "allow-new writes added finding")
        (memory-fs/write! path "[1 2 3]")
        (is (some? (:error (core/baseline-write-refusal baseline-file #{kept} false)))
            "unreadable baseline is refused")
        (is (nil? (core/baseline-write-refusal baseline-file #{kept} true))
            "allow-new overwrites unreadable baseline")))))

(deftest baseline-compare-integration-test
  (let [enabled-groups [re-frame/group spade/group]
        run-results [(core/run (disk/typed-path fixture-dir) enabled-groups)]
        found (baseline/collect-identities run-results)]

    (testing "all issues in baseline — nothing new"
      (let [{:keys [new present fixed]} (baseline/diff-baseline found found)]
        (is (empty? new))
        (is (= found present))
        (is (empty? fixed))))

    (testing "empty baseline — everything is new"
      (let [{:keys [new present fixed]} (baseline/diff-baseline #{} found)]
        (is (= found new))
        (is (empty? present))
        (is (empty? fixed))))

    (testing "extra baseline issue — shows as fixed"
      (let [extra {:rule :unused-subs
                   :key :app/gone}
            baseline-with-extra (conj found extra)
            {:keys [new present fixed]} (baseline/diff-baseline baseline-with-extra found)]
        (is (empty? new))
        (is (= found present))
        (is (= #{extra} fixed))))))

(def ^:private blocking-issue
  {:kw :app/a
   :file "a.cljs"
   :row 1
   :tier :bugs})

(def ^:private non-blocking-issue
  {:kw :app/b
   :file "b.cljs"
   :row 2
   :tier :cleanup})

(deftest standalone-failed?-test
  (testing "without --fail-on, falls back to group/failed?"
    (let [run-results [{:source-dir (disk/path "src")
                        :group-results [{:unused-subs [blocking-issue]}]}]]
      (is (true? (core/standalone-failed? {:enabled-groups [re-frame/group]
                                           :run-results run-results}))
          ":unused-subs causes group/failed? to return truthy"))
    (let [run-results [{:source-dir (disk/path "src")
                        :group-results [{:unused-subs []
                                         :phantom-subs [non-blocking-issue]}]}]]
      (is (false? (core/standalone-failed? {:enabled-groups [re-frame/group]
                                            :run-results run-results}))
          "phantom-subs alone does not trigger group/failed?")))

  (testing "with --fail-on rule set, only listed rules cause failure"
    (let [run-results [{:source-dir (disk/path "src")
                        :group-results [{:unused-subs [non-blocking-issue]
                                         :phantom-subs []}]}]]
      (is (false? (core/standalone-failed? {:enabled-groups [re-frame/group]
                                            :run-results run-results
                                            :fail-on-rules #{:phantom-subs}}))
          "unused-subs issues don't fail when only phantom-subs is selected"))
    (let [run-results [{:source-dir (disk/path "src")
                        :group-results [{:unused-subs []
                                         :phantom-subs [non-blocking-issue]}]}]]
      (is (true? (core/standalone-failed? {:enabled-groups [re-frame/group]
                                           :run-results run-results
                                           :fail-on-rules #{:phantom-subs}}))
          "phantom-subs issues fail when phantom-subs is in fail-on set")))

  (testing "empty run-results never fails"
    (is (false? (core/standalone-failed? {:enabled-groups [re-frame/group]
                                          :run-results []})))
    (is (false? (core/standalone-failed? {:enabled-groups [re-frame/group]
                                          :run-results []
                                          :fail-on-rules #{:phantom-subs}})))))

(def ^:private new-bug
  {:rule :duplicate-subs
   :key :app/dup})

(def ^:private new-cleanup
  {:rule :unused-subs
   :key :app/unused})

(def ^:private fixed-issue
  {:rule :unused-subs
   :key :app/gone})

(deftest baseline-failed?-test
  (testing "without --fail-on (nil rules)"
    (is (false? (core/baseline-failed? {:new-issues #{}
                                        :fixed-issues #{}}))
        "no new, no fixed -> pass")
    (is (true? (core/baseline-failed? {:new-issues #{new-cleanup}
                                       :fixed-issues #{}}))
        "any new issue fails when fail-on is unset")
    (is (false? (core/baseline-failed? {:new-issues #{}
                                        :fixed-issues #{fixed-issue}}))
        "fixed without strict -> pass")
    (is (true? (core/baseline-failed? {:new-issues #{}
                                       :fixed-issues #{fixed-issue}
                                       :strict-baseline true}))
        "fixed with strict -> fail"))

  (testing "with --fail-on bugs"
    (let [fail-on #{:duplicate-subs :duplicate-events}]
      (is (true? (core/baseline-failed? {:new-issues #{new-bug}
                                         :fixed-issues #{}
                                         :fail-on-rules fail-on}))
          "new bug fails")
      (is (false? (core/baseline-failed? {:new-issues #{new-cleanup}
                                          :fixed-issues #{}
                                          :fail-on-rules fail-on}))
          "new cleanup does not fail when only bugs selected")
      (is (true? (core/baseline-failed? {:new-issues #{new-bug new-cleanup}
                                         :fixed-issues #{}
                                         :fail-on-rules fail-on}))
          "mixed new issues: bug still fails")))

  (testing "baseline issues never fail (that's the point)"
    (is (false? (core/baseline-failed? {:new-issues #{}
                                        :fixed-issues #{}
                                        :fail-on-rules #{:duplicate-subs}}))
        "no new issues, even with fail-on set"))

  (testing "fixed issues with strict ignore fail-on tier"
    (is (true? (core/baseline-failed? {:new-issues #{}
                                       :fixed-issues #{fixed-issue}
                                       :fail-on-rules #{:duplicate-subs}
                                       :strict-baseline true}))
        "strict fails on fixed regardless of tier"))

  (testing "combined: new bug + fixed cleanup, with strict and fail-on bugs"
    (is (true? (core/baseline-failed? {:new-issues #{new-bug}
                                       :fixed-issues #{fixed-issue}
                                       :fail-on-rules #{:duplicate-subs}
                                       :strict-baseline true})))))

(deftest baseline-with-files-filter-test
  (let [enabled-groups [re-frame/group spade/group]
        run-results [(core/run (disk/typed-path fixture-dir) enabled-groups)]
        all-ids (baseline/collect-identities run-results)
        filtered-results (#'core/filter-run-results
                          run-results
                          (FileSystems/getDefault)
                          [(str (.toAbsolutePath (disk/path fixture-dir "subs.cljs")))])
        filtered-ids (baseline/collect-identities filtered-results)]
    (is (< (count filtered-ids) (count all-ids))
        "filtering reduces issue count")
    (is (every? #(contains? all-ids %) filtered-ids)
        "filtered ids are a subset of all ids")))

(deftest standalone-severity-test
  (let [label (fn [fail-on-rules rule]
                ((core/standalone-severity fail-on-rules) {:group re-frame/group
                                                           :items [{:kw :app/sub}]
                                                           :rule rule}))]
    (is (= "error" (label nil :duplicate-subs))
        "rule that fails its group labeled error")
    (is (= "warning" (label nil :phantom-subs))
        "rule that only reports labeled warning")
    (is (= "info" (label nil :dynamic-sites))
        "info-only rule labeled info")
    (is (= "error" (label #{:phantom-subs} :phantom-subs))
        "--fail-on rule labeled error")
    (is (= "warning" (label #{:phantom-subs} :duplicate-subs))
        "--fail-on replaces group's own check")
    (is (= "info" (label #{:phantom-subs} :dynamic-sites))
        "info-only rule outside --fail-on stays info")))

(deftest failed-splits-per-rule-test
  (doseq [g default-groups
          rule (keys (group/rule->tier g))]
    (let [items [{:kw :app/x
                  :file "a.cljs"
                  :row 1}]
          others (into {} (map (fn [other] [other []])) (keys (group/rule->tier g)))]
      (is (= (boolean (group/failed? g {rule items}))
             (boolean (group/failed? g (assoc others rule items))))
          (str (group/group-id g) " " rule " fails alone as it does among the other rules"))))
  (doseq [g default-groups
          :let [rules (keys (group/rule->tier g))
                items [{:kw :app/x
                        :file "a.cljs"
                        :row 1}]]]
    (is (= (boolean (group/failed? g (into {} (map (fn [rule] [rule items])) rules)))
           (boolean (some #(group/failed? g {% items}) rules)))
        (str (group/group-id g) " fails exactly when one of its rules fails alone"))))

(deftest baseline-severity-test
  (let [new-item {:kw :app/new
                  :file "a.cljs"
                  :row 1}
        old-item {:kw :app/old
                  :file "a.cljs"
                  :row 2}
        new-issues #{(baseline/issue->identity :unused-subs new-item)}
        label (fn [fail-on-rules item]
                ((core/baseline-severity new-issues fail-on-rules) {:item item
                                                                    :rule :unused-subs}))]
    (is (= "error" (label nil new-item))
        "new finding labeled error")
    (is (= "warning" (label #{:duplicate-subs} new-item))
        "new finding outside --fail-on labeled warning")
    (is (= "error" (label #{:unused-subs} new-item))
        "new finding in --fail-on labeled error")
    (is (= "baseline" (label nil old-item))
        "baselined finding labeled baseline")))

(defn- parse-jobs [& args]
  (let [{:keys [options errors]} (cli/parse-opts (vec args) core/cli-options)]
    {:errors errors
     :jobs (:jobs options)}))

(deftest jobs-option-test
  (is (= {:errors nil
          :jobs nil}
         (parse-jobs))
      "absent leaves default to processor count")
  (is (= {:errors nil
          :jobs 1}
         (parse-jobs "--jobs" "1")))
  (is (= {:errors nil
          :jobs 4}
         (parse-jobs "--jobs" "4")))
  (is (= {:errors nil
          :jobs 256}
         (parse-jobs "--jobs" "256"))
      "accepts limit")
  (is (= {:errors ["Failed to validate \"--jobs 257\": Must be at most 256"]
          :jobs nil}
         (parse-jobs "--jobs" "257"))
      "rejects value above limit")
  (doseq [value ["0" "-2" "abc" "1.5" "" "99999999999999999999"]]
    (is (= {:errors [(str "Failed to validate \"--jobs " value "\": Must be a positive integer")]
            :jobs nil}
           (parse-jobs "--jobs" value))
        (str "rejects " (pr-str value))))
  (is (= ["Missing required argument for \"--jobs N\""] (:errors (parse-jobs "--jobs")))
      "value required"))

(defn- thread-probe
  "Build a group that declares, for each file, the thread that read it."
  []
  (reify group/RuleGroup
    (group-id [_] :thread-probe)
    (group-name [_] "Thread probe")
    (analyze [_ {:keys [declarations]}] {:threads (vec declarations)})
    (summary-lines [_ _] [])
    (failed? [_ _] false)
    (suggestions [_] {})
    (docs-anchors [_] {})
    (rule->tier [_] {})
    (default-levels [_] {})
    (platforms [_] #{:cljs})
    (file-extensions [_] #{".cljs"})
    (parse-handlers [_]
      {:handle-file (fn [_ _ _]
                      {:decls [{:thread (Thread/currentThread)}]
                       :dynamics []
                       :usages []})})))

(deftest run-all-reads-files-on-jobs-threads
  (let [threads-with (fn [jobs]
                       (binding [*err* (java.io.StringWriter.)]
                         (->> (core/run-all [(disk/typed-path fixture-dir)] [(thread-probe)] nil jobs)
                              first :group-results first :threads (map :thread))))
        caller (Thread/currentThread)]
    (is (not-any? #(identical? caller %) (threads-with 1))
        "one job reads on worker")
    (is (not-any? #(identical? caller %) (threads-with 4))
        "four jobs read on workers")))

(deftest run-all-shares-style-declarations-across-directories
  (with-open [file-system (memory-fs/unix)]
    (doseq [[path source]
            [["/work/styles/style.cljs" "(ns app.styles) (defattrs button-style [] {:color :gray})"]
             ["/work/views/view.cljs"
              "(ns app.view (:require [app.styles :as styles])) [:button (styles/button-style) \"Save\"]"]
             ["/work/other/other.cljs" "(ns app.other) [:button {} \"Other\"]"]]]
      (memory-fs/write! (memory-fs/path file-system path) source))
    (doseq [[directories expected-counts] [[["styles" "views" "other"] [0 1 1]]
                                           [["other" "views" "styles"] [1 1 0]]]]
      (let [sources (mapv #(memory-fs/typed (memory-fs/path file-system (str "/work/" %))) directories)
            results (binding [*err* (java.io.StringWriter.)]
                      (core/run-all sources [a11y/group]))
            findings (mapv #(get-in % [:group-results 0 :button-missing-type]) results)]
        (is (= expected-counts (mapv count findings)))
        (is (= ["[:button (styles/button-style) \"Save\"]"] (->> findings
                                                                 second
                                                                 (mapv :form))))
        (is (= (mapv :text sources) (mapv :source-text results)))
        (is (= (mapv :path sources) (mapv :source-dir results)))))))

(deftest colors-baseline-flow
  (let [dir (temp-dir/create-dir "cljs-patrol-colors")
        src (str dir "/src")
        config-path (disk/path dir ".cljs-patrol/config.edn")
        baseline-path (str src "/.cljs-patrol/baseline.edn")
        config-source (slurp "test-projects/colors-app/.cljs-patrol/config.edn")]
    (try
      (doseq [file ["app/core.cljs" "app/tokens.cljs"]]
        (disk/write! (disk/path src file) (slurp (str "test-projects/colors-app/src/" file))))
      (disk/write! config-path config-source)
      (with-redefs [baseline/default-config-path (str config-path)]
        (is (= 0 (:exit (run-main "--only" "colors" src))))
        (is (= 0 (:exit (run-main "--only" "colors" "--baseline-write" src))))
        (is (= 2 (count (:issues (edn/read-string (slurp baseline-path))))))
        (is (= 0 (:exit (run-main "--only" "colors" "--baseline" src))))
        (disk/write! (disk/path src "app/core.cljs")
                     "(ns app.core)\n\n(def canvas-color\n  \"#fff\")\n(def chart-options {:color \"rgba(51, 102, 153, 0.4)\"})")
        (is (= 0 (:exit (run-main "--only" "colors" "--baseline" src))))
        (disk/write! (disk/path src "app/added.cljs") "(ns app.added) (def border \"#ddd\")")
        (is (= 1 (:exit (run-main "--only" "colors" "--baseline" src))))
        (let [before (slurp baseline-path)
              refused (run-main "--only" "colors" "--baseline-write" src)]
          (is (= 1 (:exit refused)))
          (is (str/includes? (:out refused) "Refusing to write"))
          (is (= before (slurp baseline-path))))
        (is (= 0 (:exit (run-main "--only" "colors" "--baseline-write" "--allow-new" src))))
        (is (= 0 (:exit (run-main "--only" "colors" "--baseline" src))))
        (disk/write! config-path "{:colors {:allowed-namespaces #{\"app.tokens\"}}}")
        (with-redefs [core/exit! (fn [_ code] (throw (AssertionError. (str "Unexpected exit: " code))))]
          (is (thrown-with-msg? AssertionError #"Unexpected exit: 0" (#'core/exit! nil 0)))
          (is (thrown-with-msg? clojure.lang.ExceptionInfo #":colors :allowed-namespaces"
                                (core/-main "--only" "colors" src)))))
      (finally
        (temp-dir/delete-dir! dir)))))

(deftest bad-native-target-stops-run
  (temp-dir/with-dir "cljs-patrol-forbid-props"
    (fn [dir]
      (let [src (str dir "/src")
            config-path (str dir "/.cljs-patrol/config.edn")]
        (disk/write! (disk/path src "app/core.cljs") "(ns app.core) (defn v [] [:button {:tabIndex 0}])")
        (disk/write! (disk/path config-path) "{:forbid-props [{:prop :tabIndex :disallowed-for :natives}]}")
        (with-redefs [baseline/default-config-path config-path]
          (is (thrown-with-msg? clojure.lang.ExceptionInfo
                                #":forbid-props :disallowed-for must be :native or a collection"
                                (core/-main "--only" "forbid-props" src))))))))

(deftest role-value-config-reaches-a11y-and-rejects-a-bad-value
  (temp-dir/with-dir "cljs-patrol-role-value"
    (fn [dir]
      (let [src (str dir "/src")
            config-path (str dir "/.cljs-patrol/config.edn")]
        (disk/write! (disk/path src "app/core.cljs") "(ns app.core) (defn view [] [:div {:role :group}])")
        (with-redefs [baseline/default-config-path config-path]
          (disk/write! (disk/path config-path) "{:a11y {:role-value :string}}")
          (let [result (run-main "--only" "a11y" "--fail-on" "cleanup" src)]
            (is (= 1 (:exit result)))
            (is (str/includes? (:out result) "role-value-spelling"))
            (is (str/includes? (:out result) "Write :role \"group\".")))
          (disk/write! (disk/path config-path) "{:a11y {:role-value :strings}}")
          (is (thrown-with-msg? clojure.lang.ExceptionInfo
                                #":a11y :role-value must be :string, :keyword or :mixed"
                                (core/-main "--only" "a11y" src))))))))

(deftest groups-declare-platform-defaults
  (is (= {:a11y #{:cljs}
          :reagent #{:cljs}
          :re-frame #{:cljs}
          :spade #{:cljs}
          :focus-ring #{:cljs}
          :forbid-props #{:cljs}
          :colors #{:cljs}
          :css-order #{:cljs}
          :typography #{:cljs}
          :react-testing-library-cljs #{:cljs}
          :docstrings #{:clj :cljs}
          :tests #{:clj :cljs}
          :layout #{:clj :cljs}
          :idioms #{:clj :cljs}
          :comments #{:clj :cljs}}
         (into {} (map (juxt group/group-id group/platforms)) default-groups))))

(deftest every-declared-rule-has-valid-platforms
  (doseq [g default-groups]
    (is (nil? (group/validate-platforms g))
        (str (group/group-id g) " declares valid platforms for every rule"))))

(deftest platform-gate-drops-js-hint-on-clj
  (let [{:keys [results]} (temp-project/run-group
                           (tests/make-group nil true)
                           {"sample_test.clj" "(ns sample-test) (deftest sample (let [^js x (f)] (is x)) (@#'private-fn))"})]
    (is (= [] (:js-hint-in-test results))
        "externs hint rule excludes JVM files")
    (is (= 1 (count (:var-deref-in-test results)))
        "var deref rule still reports in JVM tests")))

(deftest platform-gate-keeps-cljs-only-test-rules-on-cljs
  (let [{:keys [results]} (temp-project/run-group
                           tests/group
                           {"sample_test.cljs" "(ns sample-test) (deftest sample (let [^js x (f)] (is x)) (@#'private-fn))"})]
    (doseq [rule [:js-hint-in-test :var-deref-in-test]]
      (is (= 1 (count (get results rule)))
          (str rule " keeps ClojureScript behavior")))))

(deftest platform-gate-keeps-cljs-only-test-rules-on-cljc
  (let [{:keys [results]} (temp-project/run-group
                           tests/group
                           {"sample_test.cljc"
                            "(ns sample-test) #?(:cljs (deftest sample (let [^js x (f)] (is x)) (@#'private-fn)))"})]
    (doseq [rule [:js-hint-in-test :var-deref-in-test]]
      (is (= 1 (count (get results rule)))
          (str rule " keeps shared-file finding")))))

(deftest platform-gate-keeps-language-rule-on-clj
  (let [{:keys [results]} (temp-project/run-group
                           (tests/make-group nil true)
                           {"sample_test.clj" "(ns sample-test) (deftest the-sample (is true))"})]
    (is (= 1 (count (:deftest-leading-article results)))
        "language rule still reports in JVM tests")))

(deftest list-rules-shows-platforms
  (let [{:keys [exit out]} (run-main "--only" "tests" "--list-rules")]
    (is (= 0 exit)
        "listing exits successfully")
    (is (re-find #":conditional-assertion\s+\(tests\)\s+\[clj, cljs\]" out)
        "language rule lists both platforms in stable order")
    (is (re-find #":js-hint-in-test\s+\(tests\)\s+\[cljs\s*\]" out)
        "externs hint rule lists only ClojureScript")
    (is (re-find #":var-deref-in-test\s+\(tests\)\s+\[clj, cljs\]" out)
        "var deref rule lists both platforms")))

(deftest fail-on-knows-platform-excluded-rules
  (let [{:keys [exit out]} (run-main "--experimental-clj" "--only" "tests"
                                     "--fail-on" "js-hint-in-test" "test-projects/clj-app")]
    (is (= 0 exit)
        "excluded rules remain valid fail-on names")
    (is (not (str/includes? out "Unknown --fail-on"))
        "platform filtering does not change rule registry")))

(deftest tests-lint-as-config-reaches-rules
  (temp-dir/with-dir "cljs-patrol-tests-lint-as"
    (fn [dir]
      (let [src (str dir "/src")
            config-path (str dir "/.cljs-patrol/config.edn")]
        (disk/write! (disk/path src "app/check.cljs")
                     "(ns app.check (:require [my.test :as mt]))
(mt/deftest the-check (mt/is ok \"m\") (when ready (mt/is ok)))")
        (disk/write! (disk/path config-path)
                     "{:tests {:lint-as {my.test/deftest clojure.test/deftest my.test/is clojure.test/is}}}")
        (with-redefs [baseline/default-config-path config-path]
          (let [{:keys [exit out]} (run-main "--only" "tests" "--fail-on" "cleanup" src)]
            (is (= 1 exit))
            (is (str/includes? out "deftest-leading-article"))
            (is (str/includes? out "assertion-message-inline"))
            (is (str/includes? out "conditional-assertion"))))))))

(deftest invalid-tests-lint-as-target-stops-run
  (temp-dir/with-dir "cljs-patrol-tests-lint-as"
    (fn [dir]
      (let [config-path (str dir "/.cljs-patrol/config.edn")]
        (disk/write! (disk/path config-path) "{:tests {:lint-as {my.test/is clojure.test/are}}}")
        (with-redefs [baseline/default-config-path config-path
                      core/exit! (fn [_ code] (throw (AssertionError. (str "Unexpected exit: " code))))]
          (is (thrown-with-msg? clojure.lang.ExceptionInfo
                                #":tests :lint-as must be a map from qualified symbols.*clojure.test/are"
                                (core/-main "--only" "tests" (str dir)))))))))

(deftest non-map-tests-lint-as-stops-run
  (temp-dir/with-dir "cljs-patrol-tests-lint-as"
    (fn [dir]
      (let [config-path (str dir "/.cljs-patrol/config.edn")]
        (disk/write! (disk/path config-path) "{:tests {:lint-as []}}")
        (with-redefs [baseline/default-config-path config-path
                      core/exit! (fn [_ code] (throw (AssertionError. (str "Unexpected exit: " code))))]
          (is (thrown-with-msg? clojure.lang.ExceptionInfo
                                #":tests :lint-as must be a map.*\[\]"
                                (core/-main "--only" "tests" (str dir)))))))))

(defn- level-policy [config options baseline?]
  (binding [*err* (java.io.StringWriter.)]
    (severity/policy default-groups config options baseline?)))

(deftest confirmation-default-labels-and-exit-status
  (doseq [[g rule] (for [g default-groups rule (keys (group/suggestions g))] [g rule])
          [baseline? strict? fail-on disabled?] (for [baseline? [false true]
                                                      strict? [false true]
                                                      fail-on [nil "" "bugs" "all"]
                                                      disabled? [false true]]
                                                  [baseline? strict? fail-on disabled?])
          :let [options (cond-> {}
                          (some? fail-on) (assoc :fail-on fail-on)
                          disabled? (assoc :disabled-rules #{rule}))
                policy (level-policy {} options baseline?)
                fail-rules (:ok (severity/parse-fail-on fail-on (severity/collect-rule->tier default-groups)))
                item {:kw :sample/check
                      :form "(check)"
                      :file "sample.cljs"
                      :row 1}
                result [{:group-results [(if disabled? {} {rule [item]})]}]
                identity (baseline/issue->identity rule item)
                new-issues (if disabled? #{} #{identity})
                old-args {:enabled-groups [g]
                          :run-results result
                          :fail-on-rules fail-rules
                          :new-issues new-issues
                          :fixed-issues #{}
                          :strict-baseline strict?}
                failed? (if baseline? core/baseline-failed? core/standalone-failed?)
                row {:group g
                     :rule rule
                     :items [item]
                     :item item}]]
    (is (= (failed? old-args) (failed? (assoc old-args :policy policy)))
        "default exit status matches old logic across run modes and deprecated flags")
    (let [old-labeler (if baseline?
                        (core/baseline-severity new-issues fail-rules)
                        (core/standalone-severity fail-rules))
          new-labeler (if baseline?
                        (core/baseline-severity new-issues policy)
                        (core/standalone-severity policy))
          rows (->> result first :group-results first keys (map (constantly row)))]
      (is (= (map old-labeler rows) (map new-labeler rows))
          "default labels match old logic for every reported rule"))))

(deftest confirmation-fail-level-and-baseline-scope
  (doseq [level [:off :info :warning :error]
          fail-level [:info :warning :error]
          baseline? [false true]
          :let [policy (level-policy {:rules {:spade/unused-styles level}
                                      :fail-level fail-level}
                                     {} baseline?)
                rank {:off -1
                      :info 0
                      :warning 1
                      :error 2}
                expected (>= (rank level) (rank fail-level))
                args {:policy policy
                      :run-results [{:group-results [{:unused-styles [{}]}]}]
                      :new-issues #{{:rule :unused-styles}}}]]
    (is (= expected (core/standalone-failed? args))
        "plain run fails exactly at or above fail level")
    (is (= expected (core/baseline-failed? args))
        "new baseline finding fails exactly at or above fail level")
    (is (false? (core/baseline-failed? (assoc args :new-issues #{})))
        "present baseline finding never fails"))
  (with-styles-project
    (fn [src file]
      (run-main "--only" "spade" "--baseline-write" src)
      (disk/write! file "(ns sample.styles)")
      (doseq [[args expected fixed-count] [[["--only" "spade"] 1 3]
                                           [["--only" "spade" "--rules" "{:spade/* :info}" "--fail-level" "error"] 1 3]
                                           [["--only" "spade" "--rules" "{:spade/* :off}"] 0 0]
                                           [["--only" "a11y" "--rules" "{:spade/* :error}"] 0 0]]]
        (let [{:keys [exit out]} (apply run-main (concat args ["--baseline" "--strict-baseline" "--output" "edn" src]))]
          (is (= expected exit)
              "strict baseline fails only on fixed entries of active rules")
          (is (= fixed-count (count (:fixed-issues (edn/read-string out))))
              "off rules and excluded groups are outside comparison scope"))))))

(deftest confirmation-output-follows-levels
  (with-styles-project
    (fn [src _]
      (doseq [baseline? [false true]
              [level fail-level label blocking warnings exit-code] [[":info" "error" "info" 0 3 0]
                                                                    [":warning" "error" "warning" 0 3 0]
                                                                    [":warning" "warning" "error" 3 0 1]
                                                                    [":error" "error" "error" 3 0 1]]]
        (when baseline?
          (with-redefs [baseline/collect-identities (constantly #{})]
            (run-main "--only" "spade" "--baseline-write" "--allow-new" src)))
        (let [args (concat ["--only" "spade" "--rules" (str "{:spade/* " level "}") "--fail-level" fail-level]
                           (when baseline? ["--baseline"]))
              console (apply run-main (concat args [src]))
              report (edn/read-string (:out (apply run-main (concat args ["--output" "edn" src]))))]
          (is (re-find (re-pattern (str "\\s" label "\\s")) (:out console))
              "console labels use levels and threshold")
          (is (= blocking (:blocking-count report))
              "edn blocking count follows threshold")
          (is (= warnings (:warning-count report))
              "edn warning count includes nonblocking info")
          (is (= exit-code (:exit console))
              "exit status agrees with output counts"))))))

(def ^:private main-styles-snapshot
  ;; Captured with --only spade --baseline-write at main (5ccd206).
  {:version 4
   :issues [{:rule :pseudo-in-main-map
             :ns "styles"
             :var "broken"
             :selector ":&:hover"}
            {:rule :unused-styles
             :ns "styles"
             :var "broken"}
            {:rule :unused-styles
             :ns "styles"
             :var "unused"}]
   :summary {:total 3
             :tier->total {:bugs 1
                           :deprecations 0
                           :cleanup 2}
             :rule->total {:pseudo-in-main-map 1
                           :unused-styles 2}}})

(deftest confirmation-baseline-identities-unchanged
  (with-styles-project
    (fn [src _]
      (let [path (str src "/.cljs-patrol/baseline.edn")]
        (doseq [args [[] ["--rules" "{:spade/* :info}"]]]
          (is (= 0 (:exit (apply run-main (concat ["--only" "spade" "--baseline-write"] args [src]))))
              "baseline write succeeds at every reporting level")
          (is (= main-styles-snapshot (select-keys (edn/read-string (slurp path)) [:version :issues :summary]))
              "identities version and summary match independent main snapshot"))
        (is (= 0 (:exit (run-main "--only" "spade" "--rules" "{:spade/unused-styles :off}" "--baseline-write" src)))
            "off-rule baseline write succeeds")
        (is (= [:pseudo-in-main-map] (->> (slurp path) edn/read-string :issues (mapv :rule)))
            "baseline write excludes only off findings")))))

(deftest confirmation-list-rules-and-rule-pages
  (let [{:keys [exit out]} (run-main "--only" "spade" "--rules" "{:spade/* :off :unused-styles :info}" "--list-rules")]
    (is (= 0 exit)
        "list rules needs no source path")
    (is (str/includes? out ":spade/unused-styles default :error current :info")
        "list rules prints qualified key with default and current levels")
    (is (str/includes? out ":spade/defattrs-as-data default :warning current :off")
        "list rules applies specificity to every rule"))
  (doseq [g default-groups
          [rule level] (group/default-levels g)
          :let [page (slurp (str "docs/rules/" (name (group/group-id g)) ".md"))]]
    (is (str/includes? page (str "`" (name rule) "` · default `" level "` · key `:"
                                 (name (group/group-id g)) "/" (name rule) "`"))
        "rule page shows bare id default and qualified selector")))

(deftest rules-cli-validates-and-merges-config
  (doseq [[config args expected] [[{:rules {:unused-styles :off}} ["--rules" "{:spade/unused-styles :info}"] 0]
                                  [{:rules {:spade/* :off}} ["--rules" "{:tier/cleanup :error}"] 0]
                                  [{} ["--rules" "{:missing :error}"] 1]
                                  [{} ["--rules" "{:unused-styles :warn}"] 1]
                                  [{} ["--fail-level" "off"] 1]
                                  [{} ["--rules" "{"] 1]
                                  [{:fail-on []} ["--fail-level" "error"] 1 3]
                                  [{:rules {}} ["--disable-rules" "unused-styles"] 1]]]
    (with-redefs [baseline/read-config (constantly config)]
      (is (= expected (:exit (apply run-main (concat ["--only" "spade" "--list-rules"] args))))
          "cli resolves maps and reports invalid or mixed settings")))
  (is (= 0 (:exit (run-main "--only" "a11y" "--rules" "{:spade/unused-styles :off}" "--list-rules")))
      "qualified rule of excluded group remains valid"))

(deftest legacy-plain-exit-fails-when-any-group-fails
  (is (true? (core/standalone-failed?
              {:enabled-groups [spade/group tests/group]
               :run-results [{:group-results [{:unused-styles [{}]} {:conditional-assertion [{}]}]}]}))
      "nonblocking group cannot mask another group's failure"))

(deftest baseline-html-counts-only-new-blocking-findings
  (with-styles-project
    (fn [src _]
      (with-redefs [baseline/collect-identities (constantly #{})]
        (run-main "--only" "spade" "--baseline-write" src))
      (let [counts (atom nil)]
        (with-redefs [html/write-baseline-report (fn [_ _ _ _ _ _ blocking warnings]
                                                   (reset! counts [blocking warnings]))]
          (let [{:keys [exit]} (run-main "--only" "spade" "--baseline" "--output" "html"
                                         "--rules" "{:spade/unused-styles :warning}" "--fail-level" "error" src)]
            (is (= 1 exit)
                "new default error still fails baseline run")
            (is (= [1 2] @counts)
                "html receives blocking count and remaining warning count")))))))

(defn- with-review-project [source f]
  (temp-dir/with-dir "cljs-patrol-rule-levels"
    (fn [dir]
      (let [src (str dir "/src")]
        (disk/write! (disk/path src "view.cljs") source)
        (f src dir)))))

(deftest deprecated-fail-on-empty-enabled-tier-uses-group-check
  (with-review-project "(ns view) (def view [:img])"
    (fn [src _]
      (let [{:keys [exit out]} (run-main "--only" "a11y" "--fail-on" "deprecations" src)]
        (is (= 1 exit)
            "empty enabled tier falls back to group check")
        (is (re-find #"error.*img-alt-missing" out)
            "fallback finding keeps error label")))))

(deftest deprecated-fail-on-rejects-excluded-rule
  (let [{:keys [exit out]} (run-main "--only" "a11y" "--fail-on" "unused-styles" "--list-rules")]
    (is (= 1 exit)
        "excluded rule is invalid for deprecated fail-on")
    (is (str/includes? out "Unknown --fail-on")
        "error identifies legacy selector"))
  (is (= 0 (:exit (run-main "--only" "a11y" "--disable-rules" "unused-styles" "--list-rules")))
      "disabled rules still validate against full catalog"))

(deftest disabled-rules-migration-keeps-mode-defaults
  (with-review-project "(ns view) (defn choose [x] (cond x :chosen :else nil))"
    (fn [src _]
      (baseline/write-baseline (disk/path src ".cljs-patrol/baseline.edn") #{})
      (doseq [baseline? [false true]]
        (let [args (concat ["--only" "idioms"] (when baseline? ["--baseline"]) [src])
              original (with-redefs [baseline/read-config (constantly {:disabled-rules #{:unused-styles}})]
                         (apply run-main args))
              replacement (some-> (re-find #" Use (\{.*\})\." (:err original)) second edn/read-string)]
          (is (= {:rules {:spade/unused-styles :off}} replacement)
              "disabled-only warning contains no resolved defaults")
          (doseq [[next-baseline? expected-exit] [[false 0] [true 1]]]
            (let [next-args (concat ["--only" "idioms"] (when next-baseline? ["--baseline"]) [src])
                  migrated (with-redefs [baseline/read-config (constantly replacement)]
                             (apply run-main next-args))]
              (is (= expected-exit (:exit migrated))
                  "copied replacement preserves plain and baseline defaults"))))))))

(deftest baseline-html-uses-each-source-root
  (with-review-project "(ns view) (def view [:div])"
    (fn [src dir]
      (let [test-src (str dir "/test")
            report (str dir "/report.html")]
        (disk/write! (disk/path test-src "view.cljs") "(ns view) (def view [:img])")
        (baseline/write-baseline (disk/path src ".cljs-patrol/baseline.edn") #{})
        (with-redefs [core/report-file report]
          (is (= 1 (:exit (run-main "--only" "a11y" "--baseline" "--output" "html" src test-src)))
              "new finding under second root blocks"))
        (let [page (slurp report)]
          (is (str/includes? page "New: 1 blocking, 0 warnings.")
              "summary counts finding under second root")
          (is (= 1 (count (re-seq #">BLOCKING<" page)))
              "second-root finding gives section blocking badge")
          (is (= 1 (count (re-seq #"class=\"new-issue\"" page)))
              "second-root row is marked new"))))))

(deftest rules-cli-requires-exactly-one-map
  (with-review-project "(ns view) (defn choose [x] (cond x :chosen :else nil))"
    (fn [src _]
      (doseq [input ["{} {:cond-else-nil :error}" "{} nil" "{} )" "[]" "nil" ""]]
        (let [{:keys [exit out]} (run-main "--only" "idioms" "--rules" input src)]
          (is (= 1 exit)
              "malformed rules input is rejected")
          (is (str/includes? out "--rules")
              "error identifies rules flag")))
      (is (= 0 (:exit (run-main "--only" "idioms" "--rules" "{} ; trailing comment" src)))
          "whitespace and comments after sole map are accepted"))))

(deftest cli-error-alternatives-are-cli-tokens
  (doseq [[flag input] [["--fail-level" "warn"] ["--fail-on" "bogus"]]]
    (let [{:keys [exit out]} (run-main flag input "--list-rules")
          valid (some-> (str/split out #"Valid values: ") second str/trim (str/split #", "))]
      (is (= 1 exit)
          "unknown cli value fails")
      (is (seq valid)
          "error lists alternatives")
      (is (every? #(not (str/starts-with? % ":")) valid)
          "cli alternatives omit keyword colons")
      (doseq [value valid]
        (is (= 0 (:exit (run-main flag value "--list-rules")))
            "listed cli token is accepted verbatim")))))

(deftest config-error-alternatives-are-keywords
  (doseq [config [{:fail-level :warn} {:fail-on [:bogus]}]]
    (let [{:keys [exit out]} (with-redefs [baseline/read-config (constantly config)]
                               (run-main "--list-rules"))
          valid (some-> (str/split out #"Valid values: ") second str/trim (str/split #", "))]
      (is (= 1 exit)
          "unknown configured value fails")
      (is (every? #(str/starts-with? % ":") valid)
          "config alternatives retain keyword notation"))))

(deftest configured-fail-level-is-validated-before-cli-override
  (let [{:keys [exit out]} (with-redefs [baseline/read-config (constantly {:fail-level :warn})]
                             (run-main "--fail-level" "error" "--list-rules"))]
    (is (= 1 exit)
        "valid flag cannot hide invalid configured fail level")
    (is (str/includes? out ":warn")
        "error names invalid configured value")))

(defn- duplicate-rule-group ([id] (duplicate-rule-group id :check))
  ([id rule]
   (reify group/RuleGroup
     (group-id [_] id)
     (group-name [_] (name id))
     (parse-handlers [_] {})
     (analyze [_ _] {rule [{:file "view.cljs"
                            :row 1
                            :form "[:img]"}]})
     (summary-lines [_ _] [])
     (failed? [_ _] false)
     (suggestions [_] {rule "check view"})
     (docs-anchors [_] {})
     (rule->tier [_] {rule :bugs})
     (default-levels [_] {rule :warning})
     (platforms [_] #{:cljs})
     (file-extensions [_] #{".cljs"}))))

(deftest qualified-duplicate-rule-levels-remain-independent
  (let [groups (mapv duplicate-rule-group [:one :two])]
    (with-review-project "(ns view)"
      (fn [src _]
        (with-redefs [core/assemble-groups (constantly groups)]
          (doseq [[rules expected-levels kept excluded] [["{:one/check :off :two/check :error}" [:off :error] :two :one]
                                                         ["{:one/check :error :two/check :off}" [:error :off] :one :two]]]
            (let [listing (run-main "--rules" rules "--list-rules")
                  report (run-main "--rules" rules "--output" "edn" src)
                  data (edn/read-string (:out report))]
              (doseq [[id level] (map vector [:one :two] expected-levels)]
                (is (str/includes? (:out listing) (str ":" (name id) "/check default :warning current " level))
                    "qualified listing keeps independent current level"))
              (is (= 1 (:exit report))
                  "enabled qualified error rule blocks")
              (is (= 1 (:blocking-count data))
                  "counts use qualified group identity")
              (is (= [{:file (str (.toAbsolutePath (disk/path "view.cljs")))
                       :row 1
                       :form "[:img]"
                       :tier :bugs}]
                     (get-in data [:results kept :check]))
                  "reported rule id stays bare")
              (is (nil? (get-in data [:results excluded :check]))
                  "off selector removes only matching group finding"))))))))

(deftest readme-explains-per-key-rules-merge
  (let [readme (slurp "README.md")]
    (is (str/includes? readme "matching normalized key")
        "readme names per-key replacement")
    (is (str/includes? readme "{:rules {:idioms/* :off}}")
        "readme includes configured group selector")
    (is (str/includes? readme "--rules '{:tier/cleanup :error}'")
        "readme includes less specific cli selector"))
  (with-review-project "(ns view) (defn choose [x] (cond x :chosen :else nil))"
    (fn [src _]
      (with-redefs [baseline/read-config (constantly {:rules {:idioms/* :off}})]
        (let [{:keys [exit out]} (run-main "--only" "idioms" "--rules" "{:tier/cleanup :error}" src)]
          (is (= 0 exit)
              "cli tier does not replace configured group selector")
          (is (not (str/includes? out "cond-else-nil"))
              "configured off group still suppresses finding"))))))

(deftest references-document-legacy-dynamic-site-label
  (doseq [path ["docs/severity.md" "docs/baseline.md"]
          :let [page (slurp path)]]
    (is (re-find #"(?s)--baseline --fail-on bugs.*dynamic.*`warning`.*`info`" page)
        "reference explains legacy warning and modern info labels")))

(deftest deprecated-baseline-dynamic-site-keeps-warning-label
  (with-review-project "(ns view (:require [re-frame.core :as rf])) (defn send-event [event] (rf/dispatch [event]))"
    (fn [src _]
      (baseline/write-baseline (disk/path src ".cljs-patrol/baseline.edn") #{})
      (let [legacy (run-main "--only" "re-frame" "--baseline" "--fail-on" "bugs" src)
            modern (run-main "--only" "re-frame" "--baseline" "--rules" "{:tier/bugs :error}" "--fail-level" "error" src)]
        (is (= 0 (:exit legacy) (:exit modern))
            "unselected dynamic site does not block")
        (is (re-find #"warning.*dynamic-sites" (:out legacy))
            "deprecated baseline fail-on keeps legacy label")
        (is (re-find #"info.*dynamic-sites" (:out modern))
            "modern settings print info level")))))

(deftest legacy-disabled-rule-filter-keeps-sibling-findings
  (let [results [{:group-results [{:unused-styles [{}]
                                   :pseudo-in-main-map [{:form "[:img]"}]}]}]]
    (is (= [{:group-results [{:pseudo-in-main-map [{:form "[:img]"}]}]}]
           (core/filter-disabled-rules results #{:unused-styles}))
        "legacy helper arity removes only disabled bare rule")))

(deftest qualified-policy-fails-when-any-source-fails
  (let [policy (severity/policy [a11y/group] {} {} false)
        clean {:group-results [{:img-alt-missing []}]}
        failing {:group-results [{:img-alt-missing [{}]}]}]
    (doseq [results [[clean failing] [failing clean]]]
      (is (true? (core/standalone-failed? {:enabled-groups [a11y/group]
                                           :policy policy
                                           :run-results results}))
          "one failing source blocks regardless of other source"))))

(deftest baseline-default-policy-keeps-info-threshold
  (with-review-project "(ns view) (defn choose [x] (cond x :chosen :else nil))"
    (fn [src _]
      (let [groups (filter #(= :idioms (group/group-id %)) default-groups)
            sources [(disk/typed-path src)]
            path (disk/path src ".cljs-patrol/baseline.edn")]
        (baseline/write-baseline path #{})
        (is (= 1 (:exit (capture-exit #(#'core/run-baseline-compare!
                                        groups (core/run-all sources groups) {} sources {:path path
                                                                                         :text (str path)}
                                        {}))))
            "legacy baseline helper defaults to blocking new warning")))))

(deftest baseline-duplicate-bare-ids-use-qualified-thresholds
  (let [groups (mapv #(duplicate-rule-group % :img-alt-missing) [:one :two])]
    (with-review-project "(ns view)"
      (fn [src dir]
        (baseline/write-baseline (disk/path src ".cljs-patrol/baseline.edn") #{})
        (with-redefs [core/assemble-groups (constantly groups)
                      core/report-file (str dir "/report.html")]
          (doseq [[rules expected-blocking] [["{:one/img-alt-missing :warning :two/img-alt-missing :warning}" 0]
                                             ["{:one/img-alt-missing :warning :two/img-alt-missing :error}" 1]]]
            (let [args ["--baseline" "--rules" rules "--fail-level" "error"]
                  report (apply run-main (concat args ["--output" "edn" src]))
                  data (edn/read-string (:out report))]
              (is (= expected-blocking (:exit report) (:blocking-count data))
                  "baseline exit and count follow contributing qualified rules")
              (is (= 1 (+ (:blocking-count data) (:warning-count data)))
                  "unchanged bare baseline identity stays deduplicated")
              (is (= :img-alt-missing (get-in data [:new-issues 0 :rule]))
                  "baseline report keeps bare rule id")
              (is (= expected-blocking (:exit (apply run-main (concat args ["--output" "html" src]))))
                  "html exit follows qualified identity policy")
              (is (str/includes? (slurp (str dir "/report.html")) (str "New: " expected-blocking " blocking"))
                  "html count follows qualified identity policy"))))))))
