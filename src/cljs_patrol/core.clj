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
   [cljs-patrol.groups.style-values :as style-values]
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
   (spade/make-group (get config :spade))
   reagent/group
   typography/group
   (colors/make-group (:colors config) (get-in config [:tests :paths]))
   (style-values/make-group (get config :style-values []))
   (focus-ring/make-group (get config :focus-ring))
   (forbid-props/make-group (get config :forbid-props))
   (a11y/make-group (get config :a11y))
   (docstrings/make-group (get config :docstrings) clj?)
   (css-order/make-group (get config :css-order))
   (tests/make-group (get config :tests) clj?)
   (react-testing-library-cljs/make-group (:react-testing-library-cljs config)
                                          (get-in config [:tests :paths])
                                          (get-in config [:tests :lint-as]))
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
   [nil "--rules EDN" "Rule levels as an EDN map; merges with configured :rules"
    :parse-fn #(read-rules %)
    :assoc-fn (fn [options k rules]
                (assoc options k (severity/resolve-rules (severity/rule-catalog (assemble-groups {} false)) rules)))]
   [nil "--fail-level LEVEL" "Lowest blocking level: info, warning or error"
    :parse-fn keyword
    :assoc-fn (fn [options k level]
                (assoc options k (:fail-level (severity/policy [] {} {:fail-level level} false))))]
   [nil "--output FORMAT" "Output format: html, edn, or markdown"
    :parse-fn keyword]
   [nil "--files FILES" "Limit results to these files (comma-separated)"
    :parse-fn #(str/split % #",")]
   [nil "--baseline-write" "Write current issues to baseline file and exit 0"]
   [nil "--allow-new" "Let --baseline-write add issues the existing baseline does not have"]
   [nil "--baseline" "Compare against baseline; exit 1 only on new issues"]
   [nil "--strict-baseline" "Also fail if baseline issues are no longer present"]
   [nil "--quiet-baseline" "Only print new issues, suppress baseline issues"]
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

(defn filter-off-rules [run-results off-rules]
  (mapv (fn [rr]
          (update rr :group-results #(mapv (fn [result] (apply dissoc result off-rules)) %)))
        run-results))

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

(defn standalone-failed? [{:keys [run-results policy]}]
  (let [rules (->> policy :levels keys (into #{} (filter #(severity/blocking? policy %))))]
    (boolean (any-rule-issue? run-results rules))))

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

  Each also carries `:unreadable-files`, each {:file :unreadable reason} of that source the reader could not parse.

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
     (mapv (fn [source {:keys [declarations dynamic-sites usages file-results unreadable-files]}]
             (let [evidence (vals (into run-files (map file-entry) file-results))]
               (assoc (analyze-groups source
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
                                      recorder)
                      :unreadable-files unreadable-files)))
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

(defn baseline-severity
  "Label a new finding by level, and any other as baseline."
  [new-issues policy]
  (fn [{:keys [source-dir rule item]}]
    (if (contains? new-issues (baseline/issue->identity rule item source-dir))
      (severity/label policy rule)
      "baseline")))

(defn baseline-console-rows
  "Return {:findings rows to print :present rows in the baseline}; quiet leaves the baselined rows out of :findings."
  [enabled-groups run-results new-issues policy quiet?]
  (let [findings (console-findings enabled-groups run-results (baseline-severity new-issues policy))
        baselined? #(= "baseline" (:severity %))]
    {:findings (cond->> findings
                 quiet? (remove baselined?))
     :present (->> findings
                   (filter baselined?)
                   count)}))

(def ^:private slowest-files-shown 10)

(def ^:private report-file "report.html")

(defn- unreadable-files
  "Give each file of `run-results` that the reader could not parse, once per file however its root spells it."
  [run-results]
  (->> run-results
       (mapcat (fn [{:keys [source-dir unreadable-files]}]
                 (let [file-system (fs/file-system-of source-dir)]
                   (map #(vector (fs/normalized-absolute (fs/path file-system (:file %))) %) unreadable-files))))
       (reduce (fn [[seen files] [id file]]
                 (if (contains? seen id)
                   [seen files]
                   [(conj seen id) (conj files file)]))
               [#{} []])
       second))

(defn- print-unreadable!
  "Print each of `files` to stderr, saying that nothing in it was checked."
  [files]
  (binding [*out* *err*]
    (println (str "\nError: could not parse " (count files) " file(s), so nothing in them was checked:"))
    (doseq [{:keys [file unreadable]} files]
      (println (str "  " file ": " unreadable)))))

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
  (console/print-report (:findings (baseline-console-rows enabled-groups run-results added
                                                          (assoc (:policy opts) :fail-level :info) true))
                        {:docs (docs-by-rule enabled-groups)})
  (println (str "\nRefusing to write " baseline-text ": the findings above are not in it."
                " Fix them, or pass --allow-new to add them."))
  (exit! opts 1))

(defn- run-baseline-write! [enabled-groups run-results opts baseline rule->tier]
  (let [identities (baseline/collect-identities run-results)
        {:keys [path text]} baseline]
    (when-let [unreadable (seq (unreadable-files run-results))]
      (print-unreadable! unreadable)
      (println (str "\nRefusing to write " text ": it would miss the findings in the files above."))
      (exit! opts 1))
    (when-let [{:keys [added error]} (baseline-write-refusal baseline identities (:allow-new opts))]
      (if error
        (do
          (println (str "Error: " error))
          (exit! opts 1))
        (refuse-baseline-write! enabled-groups run-results text added opts)))
    (baseline/write-baseline path identities rule->tier)
    (println (str "Wrote baseline with " (count identities) " entries to " text))
    (exit! opts 0)))

(defn- run-baseline-compare! [enabled-groups run-results opts sources baseline rule->tier]
  (let [{:keys [ok error]} (baseline/read-baseline baseline)]
    (when error
      (println (str "Error: " error))
      (exit! opts 1))
    (let [found (baseline/collect-identities run-results)
          active-rules (into #{} (for [g enabled-groups
                                       rule (keys (group/suggestions g))
                                       :when (not (contains? (:off-rules opts) rule))]
                                   rule))
          {new-issues :new
           present :present
           all-fixed :fixed} (baseline/diff-baseline
                              (into #{} (filter #(contains? active-rules (:rule %))) ok)
                              found)
          policy (:policy opts)
          blocking-new (filter #(severity/blocking? policy (:rule %)) new-issues)
          unreadable (unreadable-files run-results)
          ;; An unreadable file reports nothing, so its baselined findings would look fixed.
          fixed (if (seq unreadable) #{} all-fixed)
          exit-code (if (or (seq blocking-new) (seq unreadable) (and (:strict-baseline opts) (seq fixed))) 1 0)]
      (when (= :markdown (:output opts))
        (println "Error: --output markdown is not supported with --baseline.")
        (exit! opts 1))
      (case (:output opts)
        :edn (edn-reporter/print-baseline-report
              sources new-issues present fixed exit-code
              policy rule->tier unreadable)
        :html (do
                (html-reporter/write-baseline-report
                 enabled-groups run-results (:report-path opts)
                 new-issues (count fixed) policy)
                (println (str "Report written to " (:report-path opts))))
        (let [{:keys [findings present]} (baseline-console-rows enabled-groups run-results new-issues policy
                                                                (:quiet-baseline opts))]
          (console/print-report findings
                                {:baseline {:fixed (count fixed)
                                            :present present
                                            :strict? (boolean (:strict-baseline opts))}
                                 :docs (docs-by-rule enabled-groups)
                                 :unreadable (count unreadable)})))
      (when (seq unreadable)
        (print-unreadable! unreadable))
      (exit! opts exit-code))))

(defn- run-standalone! [enabled-groups run-results opts sources]
  (let [policy (:policy opts)
        unreadable (unreadable-files run-results)
        any-failed? (or (seq unreadable)
                        (standalone-failed? {:enabled-groups enabled-groups
                                             :run-results run-results
                                             :policy policy}))]
    (case (:output opts)
      :html (do
              (html-reporter/write-report enabled-groups run-results (:report-path opts) policy)
              (println (str "Report written to " (:report-path opts)))
              (doseq [{:keys [group-results]} run-results]
                (print-summary enabled-groups group-results)))
      :edn (edn-reporter/print-report enabled-groups sources run-results policy unreadable)
      :markdown (md-reporter/print-report enabled-groups sources run-results)
      (console/print-report (console-findings enabled-groups run-results (fn [{:keys [rule]}] (severity/label policy rule)))
                            {:docs (docs-by-rule enabled-groups)
                             :unreadable (count unreadable)}))
    (when (seq unreadable)
      (print-unreadable! unreadable))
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

(def ^:private removed-cli-options
  [[nil "--fail-on"
    :assoc-fn (fn [_ _ _] (severity/removed-setting! "--fail-on" "--rules and --fail-level"))]
   [nil "--disable-rules"
    :assoc-fn (fn [_ _ _] (severity/removed-setting! "--disable-rules" "--rules"))]])

(defn -main [& args]
  (let [{:keys [options arguments errors summary]}
        (try
          (cli/parse-opts args (into cli-options removed-cli-options)
                          :summary-fn #(cli/summarize (remove (comp #{:fail-on :disable-rules} :id) %)))
          (catch clojure.lang.ExceptionInfo e
            (println (str "Error: " (ex-message e)))
            (exit! nil 1)))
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
                     (select-keys options [:only :disable :output :files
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
                   (severity/policy all-groups config options (:baseline base-opts))
                   (catch clojure.lang.ExceptionInfo e
                     (println (str "Error: " (.getMessage e)))
                     (exit! nil 1)))
          off-rules (severity/off-rules policy)
          opts (assoc base-opts
                      :policy policy
                      :off-rules off-rules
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
              run-results (cond-> (filter-off-rules analyzed off-rules)
                            (:files opts) (filter-run-results file-system (:files opts)))]
          (cond
            (:baseline-write opts)
            (run-baseline-write! enabled-groups run-results opts baseline-file rule->tier)

            (:baseline opts)
            (run-baseline-compare! enabled-groups run-results opts sources baseline-file rule->tier)

            :else
            (run-standalone! enabled-groups run-results opts sources)))))))
