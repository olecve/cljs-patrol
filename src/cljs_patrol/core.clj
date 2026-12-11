(ns cljs-patrol.core
  "Entry point for the cljs-patrol CLI tool.

  Detects unused re-frame subscriptions, events, and Spade style declarations via
  static analysis of ClojureScript source files. Exits with code 1 when unused
  code is found, making it suitable for use in CI pipelines."
  (:gen-class)
  (:require
   [cljs-patrol.baseline :as baseline]
   [cljs-patrol.fs :as fs]
   [cljs-patrol.group :as group]
   [cljs-patrol.groups.a11y :as a11y]
   [cljs-patrol.groups.colors :as colors]
   [cljs-patrol.groups.comments :as comments]
   [cljs-patrol.groups.css-order :as css-order]
   [cljs-patrol.groups.css-order.orders :as orders]
   [cljs-patrol.groups.docstrings :as docstrings]
   [cljs-patrol.groups.focus-ring :as focus-ring]
   [cljs-patrol.groups.forbid-props :as forbid-props]
   [cljs-patrol.groups.idioms :as idioms]
   [cljs-patrol.groups.layout :as layout]
   [cljs-patrol.groups.re-frame :as re-frame]
   [cljs-patrol.groups.react-testing-library-cljs :as react-testing-library-cljs]
   [cljs-patrol.groups.reagent :as reagent]
   [cljs-patrol.groups.spade :as spade]
   [cljs-patrol.groups.tests :as tests]
   [cljs-patrol.groups.typography :as typography]
   [cljs-patrol.parser :as parser]
   [cljs-patrol.reporters.console :as console]
   [cljs-patrol.reporters.edn :as edn-reporter]
   [cljs-patrol.reporters.html :as html-reporter]
   [cljs-patrol.reporters.markdown :as md-reporter]
   [cljs-patrol.severity :as severity]
   [cljs-patrol.timings :as timings]
   [clojure.edn :as edn]
   [clojure.string :as str]
   [clojure.tools.cli :as cli])
  (:import
   (java.nio.file
    FileSystems)))

(defn- assemble-groups
  "Build every rule group from `config`.

  `clj?` is the experimental `.clj` mode: it reaches only `docstrings`, `tests`,
  `layout`, `idioms` and `comments`, whose rules are about Clojure the language rather than about ClojureScript, and
  leaves every group that reads Hiccup, re-frame or Spade on `.cljs`/`.cljc` alone."
  [config clj?]
  [re-frame/group
   spade/group
   reagent/group
   typography/group
   (colors/make-group (:colors config) (get-in config [:tests :paths]))
   (focus-ring/make-group (get config :focus-ring))
   (forbid-props/make-group (get config :forbid-props))
   (a11y/make-group (get config :a11y))
   (docstrings/make-group (get config :docstrings) clj?)
   (css-order/make-group (get config :css-order))
   (tests/make-group (get config :tests) clj?)
   (react-testing-library-cljs/make-group (get config :react-testing-library-cljs))
   (layout/make-group (get config :layout) clj?)
   (idioms/make-group (get config :idioms) clj?)
   (comments/make-group (get config :comments) clj?)])

(defn- experimental-clj?
  "Resolve the experimental `.clj` mode from CLI options and config.

  Tested on `some?` rather than truthiness: the flag is absent as nil and written out as
  false, and only the first of those may fall through to the config value, or
  `--no-experimental-clj` could never turn a configured true back off."
  [options config]
  (boolean (if (some? (:experimental-clj options))
             (:experimental-clj options)
             (:experimental-clj config))))

(defn- clj-reading-groups [enabled-groups]
  (filter #(contains? (group/file-extensions %) ".clj") enabled-groups))

(defn- filter-groups [all-groups {:keys [disable only]}]
  (cond
    only (filter #(contains? only (group/group-id %)) all-groups)
    (seq disable) (remove #(contains? disable (group/group-id %)) all-groups)
    :else all-groups))

(defn- read-rules [input]
  (with-open [reader (java.io.PushbackReader. (java.io.StringReader. input))]
    (let [eof (Object.)
          rules (edn/read {:eof eof} reader)]
      (when-not (and (map? rules) (identical? eof (edn/read {:eof eof} reader)))
        (throw (ex-info "--rules requires exactly one EDN map." {})))
      rules)))

(def cli-options
  "The CLI option table.

  Public because tools.cli derives each option's id from its string, so the only thing
  tying a flag to the key the rest of the code reads is text a test should be able to see."
  [[nil "--only GROUPS" "Enable only these groups (comma-separated)"
    :parse-fn #(->> (str/split % #",")
                    (map keyword)
                    set)]
   [nil "--disable GROUPS" "Disable these groups (comma-separated)"
    :parse-fn #(->> (str/split % #",")
                    (map keyword)
                    set)]
   [nil "--disable-rules RULES" "Disable these rules (comma-separated); overrides :disabled-rules"
    :id :disabled-rules
    :parse-fn #(->> (str/split % #",") (remove str/blank?) (map keyword) set)]
   [nil "--rules EDN" "Rule levels as an EDN map; merges with configured :rules"
    :parse-fn #(read-rules %)]
   [nil "--fail-level LEVEL" "Lowest blocking level: info, warning or error"
    :parse-fn keyword]
   [nil "--output FORMAT" "Output format: html, edn, or markdown"
    :parse-fn keyword]
   [nil "--files FILES" "Limit results to these files (comma-separated)"
    :parse-fn #(str/split % #",")]
   [nil "--baseline-write" "Write current issues to baseline file and exit 0"]
   [nil "--allow-new" "Let --baseline-write add issues the existing baseline does not have"]
   [nil "--baseline" "Compare against baseline; exit 1 only on new issues"]
   [nil "--strict-baseline" "Also fail if baseline issues are no longer present"]
   [nil "--quiet-baseline" "Only print new issues, suppress baseline issues"]
   [nil "--fail-on TIERS_OR_RULES"
    "Comma-separated list of tiers (bugs/deprecations/cleanup), rule keys, or 'all'"]
   [nil "--css-order ORDER"
    (str "Property-order table for the css-order group: "
         (->> orders/names
              (map name)
              (str/join ", ")) " (default " (name orders/default-order) ")")
    :parse-fn keyword]
   [nil "--higher-order-weight N" "Weight of higher-order core calls; overrides :idioms :higher-order-weight"
    :parse-fn parse-long
    :validate [pos-int? "Must be a positive integer"]]
   [nil "--[no-]experimental-clj" "Experimental: also read .clj files (docstrings, tests, layout, idioms and comments groups only)"]
   [nil "--jobs N" "Files to analyze at once, at most 256 (default: the number of processors; 1 reads them one at a time)"
    :parse-fn parse-long
    :validate [#(and % (pos? %)) "Must be a positive integer"
               #(<= % 256) "Must be at most 256"]]
   [nil "--timings" "Print where the run spent its time to stderr: phases, groups, slowest files"]
   [nil "--list-rules" "Print all rules grouped by tier and exit"]
   ["-h" "--help"]])

(defn- filter-result [result file-system files-set]
  (->> result
       (map (fn [[k v]]
              [k (if (sequential? v)
                   (filterv #(contains? files-set (fs/normalized-absolute (fs/path file-system (:file %)))) v)
                   v)]))
       (into {})))

(defn- filter-run-results
  "Keep the findings of run-results that are in one of `files`, the texts of `--files`, on `file-system`.

  A text that names no file, such as the empty string, keeps no finding."
  [run-results file-system files]
  (let [files-set (->> files
                       (keep #(some-> (fs/parse-path file-system %) fs/normalized-absolute))
                       set)]
    (mapv (fn [rr]
            (update rr :group-results #(mapv (fn [r] (filter-result r file-system files-set)) %)))
          run-results)))

(defn filter-disabled-rules
  ([run-results disabled-rules]
   (mapv (fn [rr]
           (update rr :group-results #(mapv (fn [result] (apply dissoc result disabled-rules)) %)))
         run-results))
  ([enabled-groups run-results disabled-rules]
   (mapv (fn [rr]
           (update rr :group-results
                   #(mapv (fn [g result]
                            (into {} (remove (fn [[rule _]]
                                               (contains? disabled-rules (severity/rule-key g rule)))) result))
                          enabled-groups %)))
         run-results)))

(defn- print-summary [enabled-groups group-results]
  (println "\n=== SUMMARY ===")
  (doseq [[rule-group result] (map vector enabled-groups group-results)]
    (doseq [[label issue-count] (group/summary-lines rule-group result)]
      (println (format "  %-30s %d" label issue-count)))))

(defn- any-rule-issue?
  "True if `run-results` contains any non-empty items vector keyed by a rule in `rule-set`."
  [run-results rule-set]
  (some (fn [{:keys [group-results]}]
          (some (fn [result]
                  (some (fn [[rule-key items]]
                          (and (contains? rule-set rule-key)
                               (sequential? items)
                               (seq items)))
                        result))
                group-results))
        run-results))

(defn standalone-failed?
  "Decide whether to exit non-zero when not using --baseline.

  A resolved policy uses levels and the fail level. Legacy callers can still pass a rule set
  or omit it to use each group's check."
  [{:keys [enabled-groups run-results fail-on-rules policy]}]
  (if policy
    (if (seq enabled-groups)
      (boolean (some (fn [{:keys [group-results]}]
                       (some (fn [[g result]]
                               (some (fn [[rule items]]
                                       (and (sequential? items) (seq items)
                                            (severity/blocking? policy (severity/rule-key g rule))))
                                     result))
                             (map vector enabled-groups group-results)))
                     run-results))
      (boolean (any-rule-issue? run-results (severity/blocking-rules policy))))
    (if (seq fail-on-rules)
      (boolean (any-rule-issue? run-results fail-on-rules))
      (boolean
       (some (fn [{:keys [group-results]}]
               (some (fn [[rule-group result]] (group/failed? rule-group result))
                     (map vector enabled-groups group-results)))
             run-results)))))

(defn baseline-failed?
  "Return truthy if baseline comparison should cause a non-zero exit.

  A resolved policy applies its threshold only to new findings. Legacy callers keep these defaults:
  - When fail-on-rules is empty/nil, fails on any new issue.
  - When fail-on-rules is set, fails only on new issues whose rule is in that set.
  - When strict-baseline is truthy, additionally fails on fixed issues
    regardless of tier (forces baseline regeneration)."
  [{:keys [new-issues fixed-issues fail-on-rules strict-baseline policy]}]
  (let [blocking-new (if policy
                       (filter #(severity/blocking-identity? policy %) new-issues)
                       (if (seq fail-on-rules)
                         (filter #(contains? fail-on-rules (:rule %)) new-issues)
                         new-issues))]
    (boolean
     (or (seq blocking-new)
         (and strict-baseline (seq fixed-issues))))))

(defn- analyze-group [group parsed-data]
  (->> parsed-data
       (group/analyze group)
       (group/filter-platforms group)
       (severity/annotate-tiers group)))

(defn- analyze-group-timed [recorder group parsed-data]
  (let [started (timings/now recorder)
        result (analyze-group group parsed-data)
        nanos (- (timings/now recorder) started)]
    (timings/record-phase! recorder :analyze nanos)
    (timings/record-analyze! recorder (group/group-id group) nanos)
    result))

(defn- analyze-groups [{:keys [path text]} parsed-data enabled-groups recorder]
  {:source-dir path
   :source-text text
   :group-results (mapv (if recorder
                          #(analyze-group-timed recorder % parsed-data)
                          #(analyze-group % parsed-data))
                        enabled-groups)})

(defn run-all
  "Analyze each of sources with enabled-groups, return one {:source-dir … :source-text … :group-results [...]} per source.

  A source is {:path its `Path`, :text the folder as typed}. The text is what the progress line and the HTML report print.
  Sources in a run belong to one file system.
  Each directory is judged on its own findings, while `:usages-in-run` and `:declarations-in-run`
  hand every group the evidence from all directories of the run, once per absolute file path.
  A file shared by overlapping roots still reports findings in each root, as in separate runs.
  Each root supplies its own batch for a shared file, preserving its file path spelling.
  With `files`, representative findings are chosen from those reportable file texts; all
  files still supply evidence, and callers must filter the final results to `files`.
  With a `recorder`, the time each step took is added to it. Up to `jobs` files are read at
  once, one by default."
  ([sources enabled-groups] (run-all sources enabled-groups nil))
  ([sources enabled-groups recorder] (run-all sources enabled-groups recorder 1)) ; mutate: skip 1: worker pool clamps both zero and one to one worker
  ([sources enabled-groups recorder jobs] (run-all sources enabled-groups recorder jobs nil))
  ([sources enabled-groups recorder jobs files]
   (let [file-system (some-> sources first :path fs/file-system-of) ; mutate: skip first: sources in a run share a file system
         file-id #(fs/normalized-absolute (fs/path file-system %))
         report-files (when files (->> files
                                       (keep #(some-> (fs/parse-path file-system %) fs/normalized-absolute))
                                       set))
         reportable-file? (if files #(contains? report-files (file-id %)) (constantly true))
         parsed (mapv #(parser/analyze-project % enabled-groups recorder jobs) sources)
         file-entry (juxt (comp file-id :file) identity)
         run-files (->> parsed
                        (mapcat :file-results)
                        (into {} (map file-entry)))]
     (mapv (fn [source {:keys [declarations dynamic-sites usages file-results]}]
             (let [evidence (vals (into run-files (map file-entry) file-results))]
               (analyze-groups source
                               {:declarations declarations
                                :declarations-in-run (->> evidence
                                                          (mapcat :declarations)
                                                          vec)
                                :file-key #(some-> % file-id str)
                                :reportable-file? reportable-file?
                                :dynamic-sites dynamic-sites
                                :usages usages
                                :usages-in-run (->> evidence
                                                    (mapcat :usages)
                                                    vec)}
                               enabled-groups
                               recorder)))
           sources
           parsed))))

(defn run
  "Analyze `source`, a {:path :text} map as [[run-all]] takes, with enabled-groups."
  [source enabled-groups]
  (first (run-all [source] enabled-groups)))

(defn baseline-write-refusal
  "Decide whether --baseline-write must leave the baseline file `baseline`, a {:path :text} map, as it is.
  Returns nil to write `found`, else {:error message} for a baseline that cannot be compared
  or {:added identities} for the findings it lacks. `allow-new` writes regardless."
  [baseline found allow-new]
  (when-not allow-new
    (let [{:keys [added error]
           :as check} (baseline/find-added-identities baseline found)]
      (when (or error (seq added))
        check))))

(defn console-findings
  "Shape every finding of run-results as a console row, labeled by `severity-of`.
  It receives {:group :source-dir :rule :items :item}, items being all of that rule's findings, and the absolute
  `:source-dir`."
  [enabled-groups run-results severity-of]
  (for [{:keys [source-dir group-results]} run-results
        :let [base (fs/absolute source-dir)]
        [rule-group result] (map vector enabled-groups group-results)
        [rule-key items] result
        :when (sequential? items)
        item items]
    (console/finding rule-key
                     (severity-of {:group rule-group
                                   :item item
                                   :items items
                                   :rule rule-key
                                   :source-dir base})
                     item)))

(defn- docs-by-rule [enabled-groups]
  (into {} (mapcat group/docs-urls) enabled-groups))

(defn standalone-severity
  "Label a finding as the exit code treats it: error when it fails the run, info for a rule that never does."
  [fail-on-rules]
  (fn [{:keys [group rule items]}]
    (cond
      (map? fail-on-rules) (severity/label fail-on-rules (severity/rule-key group rule))
      (contains? fail-on-rules rule) "error"
      (nil? (get (group/rule->tier group) rule)) "info"
      (seq fail-on-rules) "warning"
      (group/failed? group {rule items}) "error"
      :else "warning")))

(defn baseline-severity
  "Label a new finding as baseline-failed? treats it, and any other as baseline."
  [new-issues fail-on-rules]
  (fn [{:keys [source-dir group rule item]}]
    (cond
      (not (contains? new-issues (baseline/issue->identity rule item source-dir))) "baseline"
      (map? fail-on-rules) (severity/label fail-on-rules (severity/rule-key group rule))
      (or (empty? fail-on-rules) (contains? fail-on-rules rule)) "error"
      :else "warning")))

(defn baseline-console-rows
  "Return {:findings rows to print :present rows in the baseline}; quiet leaves the baselined rows out of :findings."
  [enabled-groups run-results new-issues fail-on-rules quiet?]
  (let [findings (console-findings enabled-groups run-results (baseline-severity new-issues fail-on-rules))
        baselined? #(= "baseline" (:severity %))]
    {:findings (cond->> findings
                 quiet? (remove baselined?))
     :present (->> findings
                   (filter baselined?)
                   count)}))

(def ^:private slowest-files-shown 10)

(def ^:private report-file "report.html")

(defn- available-processors []
  (.availableProcessors (Runtime/getRuntime)))

(defn- exit!
  "Print the timings when the run records them, then exit with `code`."
  [options code]
  (when-let [recorder (:timings options)]
    (binding [*out* *err*]
      (println)
      (run! println (timings/report-lines (timings/summary recorder) slowest-files-shown))))
  (System/exit code))

(defn- refuse-baseline-write! [enabled-groups run-results baseline-text added opts]
  (console/print-report (:findings (baseline-console-rows enabled-groups run-results added nil true))
                        {:docs (docs-by-rule enabled-groups)})
  (println (str "\nRefusing to write " baseline-text ": the findings above are not in it."
                " Fix them, or pass --allow-new to add them."))
  (exit! opts 1))

(defn- run-baseline-write! [enabled-groups run-results opts baseline rule->tier]
  (let [identities (baseline/collect-identities run-results)
        {:keys [path text]} baseline]
    (when-let [{:keys [added error]} (baseline-write-refusal baseline identities (:allow-new opts))]
      (if error
        (do
          (println (str "Error: " error))
          (exit! opts 1))
        (refuse-baseline-write! enabled-groups run-results text added opts)))
    (baseline/write-baseline path identities rule->tier)
    (println (str "Wrote baseline with " (count identities) " entries to " text))
    (exit! opts 0)))

(defn- identity-rule-keys [enabled-groups run-results]
  (reduce (fn [keys [identity rule]] (update keys identity (fnil conj #{}) rule))
          {}
          (for [{:keys [source-dir group-results]} run-results
                [g result] (map vector enabled-groups group-results)
                [rule items] result
                :when (sequential? items)
                item items]
            [(baseline/issue->identity rule item (fs/absolute source-dir)) (severity/rule-key g rule)])))

(defn- run-baseline-compare! [enabled-groups run-results opts sources baseline rule->tier]
  (let [{:keys [ok error]} (baseline/read-baseline baseline)]
    (when error
      (println (str "Error: " error))
      (exit! opts 1))
    (let [found (baseline/collect-identities run-results)
          active-rules (into #{} (for [g enabled-groups
                                       rule (keys (group/suggestions g))
                                       :when (not (contains? (:disabled-rules opts) (severity/rule-key g rule)))]
                                   rule))
          {new-issues :new
           present :present
           fixed :fixed} (baseline/diff-baseline
                          (into #{} (filter #(contains? active-rules (:rule %))) ok)
                          found)
          fail-on-rules (assoc (or (:policy opts) (severity/policy enabled-groups {} {} true))
                               :identity-keys (identity-rule-keys enabled-groups run-results))
          exit-code (if (baseline-failed? {:new-issues new-issues
                                           :fixed-issues fixed
                                           :policy fail-on-rules
                                           :strict-baseline (:strict-baseline opts)})
                      1 0)]
      (when (= :markdown (:output opts))
        (println "Error: --output markdown is not supported with --baseline.")
        (exit! opts 1))
      (case (:output opts)
        :edn (edn-reporter/print-baseline-report
              sources new-issues present fixed exit-code
              fail-on-rules rule->tier)
        :html (let [blocking-count (->> new-issues
                                        (filter #(severity/blocking-identity? fail-on-rules %))
                                        count)
                    warning-count (- (count new-issues) blocking-count)]
                (html-reporter/write-baseline-report
                 enabled-groups run-results (:report-path opts)
                 new-issues (count fixed)
                 fail-on-rules blocking-count warning-count)
                (println (str "Report written to " (:report-path opts))))
        (let [{:keys [findings present]} (baseline-console-rows enabled-groups run-results new-issues fail-on-rules
                                                                (:quiet-baseline opts))]
          (console/print-report findings
                                {:baseline {:fixed (count fixed)
                                            :present present
                                            :strict? (boolean (:strict-baseline opts))}
                                 :docs (docs-by-rule enabled-groups)})))
      (exit! opts exit-code))))

(defn- run-standalone! [enabled-groups run-results opts sources]
  (let [fail-on-rules (:policy opts)
        any-failed? (standalone-failed? {:enabled-groups enabled-groups
                                         :run-results run-results
                                         :policy fail-on-rules})]
    (case (:output opts)
      :html (do
              (html-reporter/write-report enabled-groups run-results (:report-path opts) fail-on-rules)
              (println (str "Report written to " (:report-path opts)))
              (doseq [{:keys [group-results]} run-results]
                (print-summary enabled-groups group-results)))
      :edn (edn-reporter/print-report enabled-groups sources run-results fail-on-rules)
      :markdown (md-reporter/print-report enabled-groups sources run-results)
      (console/print-report (console-findings enabled-groups run-results (standalone-severity fail-on-rules))
                            {:docs (docs-by-rule enabled-groups)}))
    (exit! opts (if any-failed? 1 0))))

(defn- start-baseline-file
  "Give the baseline file of a baseline run as [[baseline/resolve-baseline-path]] gives it, or nil for another run.

  A configured path that names no file stops the run before any file is read. `--baseline` prints the error of a
  missing baseline, as for any missing file."
  [opts sources]
  (when (or (:baseline-write opts) (:baseline opts))
    (let [{:keys [path text]
           :as baseline} (baseline/resolve-baseline-path (:baseline-path opts) (map :path sources))]
      (cond
        path baseline
        (:baseline-write opts) (do
                                 (println (str "Error: baseline path names no file: " (pr-str text)))
                                 (exit! opts 1))
        :else (do
                (println (str "Error: " (baseline/not-found-message text)))
                (exit! opts 1))))))

(defn- override-higher-order-weight [config options]
  (if-let [weight (:higher-order-weight options)]
    (update config :idioms #(assoc (if (map? %) % {}) :higher-order-weight weight))
    config))

(defn -main [& args]
  (let [{:keys [options arguments errors summary]} (cli/parse-opts args cli-options)
        recorder (when (:timings options) (timings/recorder))]
    (when (or (:help options) (empty? args))
      (println "Usage: cljs-patrol [options] <source-dir> [<source-dir> ...]")
      (println)
      (println "  Detects unused re-frame subscriptions, events, and Spade style declarations.")
      (println "  Exits with code 1 when blocking issues are found. Use --rules and --fail-level to choose which")
      (println "  rules block CI, and --baseline to ignore pre-existing issues.")
      (println)
      (println "Options:")
      (println summary)
      (exit! nil 0))
    (when errors
      (doseq [e errors] (println e))
      (exit! nil 1))
    (when (and (:baseline-write options) (:baseline options))
      (println "Error: --baseline-write and --baseline are mutually exclusive.")
      (exit! nil 1))
    (when (and (:allow-new options) (not (:baseline-write options)))
      (println "Error: --allow-new only applies to --baseline-write.")
      (exit! nil 1))
    (when (and (:baseline-write options) (:files options))
      (println "Error: --baseline-write cannot be used with --files (would write a partial baseline).")
      (exit! nil 1))
    (let [file-system (FileSystems/getDefault)
          config (override-higher-order-weight
                  (cond-> (baseline/read-config (fs/path file-system baseline/default-config-path))
                    (:css-order options) (assoc-in [:css-order :order] (:css-order options)))
                  options)
          base-opts (baseline/merge-config
                     config
                     (select-keys options [:only :disable :disabled-rules :output :files
                                           :baseline-write :allow-new :baseline :strict-baseline
                                           :quiet-baseline]))
          sources (mapv (fn [dir]
                          {:path (fs/parse-path file-system dir)
                           :text dir})
                        arguments)
          clj? (experimental-clj? options config)
          all-groups (assemble-groups config clj?)
          enabled-groups (filter-groups all-groups base-opts)
          rule->tier (severity/collect-rule->tier enabled-groups)
          policy (try
                   (severity/policy all-groups config options (:baseline base-opts) enabled-groups)
                   (catch clojure.lang.ExceptionInfo e
                     (println (str "Error: " (.getMessage e)))
                     (exit! nil 1)))
          disabled-rules (severity/off-rules policy)
          opts (assoc base-opts
                      :policy policy
                      :disabled-rules disabled-rules
                      :report-path (fs/path file-system report-file)
                      :timings recorder)]
      (when (:list-rules options)
        (println (severity/format-rules (severity/list-rules enabled-groups policy)))
        (exit! nil 0))
      (when (empty? sources)
        (println "Error: no source directories specified")
        (exit! nil 1))
      (when-let [missing (seq (remove #(some-> (:path %) fs/exists?) sources))]
        (println (str "Error: no such path: " (->> missing
                                                   (map :text)
                                                   (str/join ", "))))
        (exit! nil 1))
      (let [baseline-file (start-baseline-file opts sources)]
        (when clj?
          (binding [*out* *err*]
            (if-let [reading (seq (clj-reading-groups enabled-groups))]
              (println (str "Experimental: reading .clj files with "
                            (->> reading
                                 (map (comp name group/group-id))
                                 (str/join " and "))
                            "."))
              (println (str "WARN: --experimental-clj does nothing here. No enabled group reads .clj; "
                            "the groups that can are docstrings, tests, layout, idioms and comments.")))))
        (let [analyzed (run-all sources enabled-groups recorder (or (:jobs options) (available-processors)) (:files opts))
              _ (some-> recorder (timings/start-phase! :report))
              run-results (cond-> (filter-disabled-rules enabled-groups analyzed disabled-rules)
                            (:files opts) (filter-run-results file-system (:files opts)))]
          (cond
            (:baseline-write opts)
            (run-baseline-write! enabled-groups run-results opts baseline-file rule->tier)

            (:baseline opts)
            (run-baseline-compare! enabled-groups run-results opts sources baseline-file rule->tier)

            :else
            (run-standalone! enabled-groups run-results opts sources)))))))
