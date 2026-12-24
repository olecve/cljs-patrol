(ns cljs-patrol.reporters.edn
  "EDN output for cljs-patrol analysis results, suitable for programmatic and AI-assisted use."
  (:require
   [cljs-patrol.fs :as fs]
   [cljs-patrol.group :as group]
   [cljs-patrol.severity :as severity]
   [clojure.set :as set]))

(defn- absolute-dirs [sources]
  (mapv #(-> % :path fs/absolute str) sources))

(defn- with-absolute-file-path [file-system item]
  (if (:file item)
    (update item :file #(fs/absolute-text file-system %))
    item))

(defn- with-absolute-file-paths [file-system result]
  (->> result
       (map (fn [[k v]]
              [k (if (sequential? v) (mapv #(with-absolute-file-path file-system %) v) v)]))
       (into {})))

(defn- merge-results [results]
  (apply merge-with (fn [a b] (if (sequential? a) (into a b) b)) results))

(defn- count-by-tier
  "Return {:blocking-count n :warning-count m} for the merged issues.
  The EDN report names these counts differently from the rest of the tool, so the keys are
  renamed here rather than in the severity namespace every other reporter reads."
  [merged policy]
  (set/rename-keys
   (severity/count-by-level (vals merged) policy)
   {:blocking :blocking-count
    :warning :warning-count}))

(defn print-report
  "Print analysis results as EDN to stdout.

  File paths are absolute for direct use with editor/tooling integrations.
  Counts follow the resolved policy. `:unreadable-files` lists each file of `unreadable` that could not be parsed,
  when there is one."
  ([enabled-groups sources run-results]
   (print-report enabled-groups sources run-results (severity/policy enabled-groups {} {} false)))
  ([enabled-groups sources run-results policy]
   (print-report enabled-groups sources run-results policy (mapcat :unreadable-files run-results)))
  ([enabled-groups sources run-results policy unreadable]
   (let [file-system (-> sources first :path fs/file-system-of)
         merged (->> enabled-groups
                     (map-indexed (fn [g-idx g]
                                    [(group/group-id g)
                                     (with-absolute-file-paths
                                       file-system
                                       (->> run-results
                                            (map #(nth (:group-results %) g-idx))
                                            merge-results))]))
                     (into {}))
         suggestions (->> enabled-groups
                          (map (fn [g] [(group/group-id g) (group/suggestions g)]))
                          (into {}))
         docs (->> enabled-groups
                   (map (fn [g] [(group/group-id g) (group/docs-urls g)]))
                   (into {}))
         output (cond-> (merge {:source-dirs (absolute-dirs sources)
                                :results merged
                                :suggestions suggestions
                                :docs docs}
                               (count-by-tier merged policy))
                  (seq unreadable) (assoc :unreadable-files
                                          (mapv #(with-absolute-file-path file-system %) unreadable)))]
     (println (pr-str output)))))

(defn- with-tier [identities rule->tier]
  (mapv #(assoc % :tier (get rule->tier (:rule %))) identities))

(defn print-baseline-report
  "Print baseline-aware analysis results as EDN to stdout.

  Always includes :new-issues, :baseline-issues, :fixed-issues, :exit-code,
  :blocking-count, and :warning-count (counts apply to the new-issues
  partition, according to the policy).
  When rule->tier is provided, issues are annotated with :tier. `:unreadable-files` lists each file that could not be
  parsed, when there is one."
  ([sources new-issues baseline-issues fixed-issues exit-code]
   (print-baseline-report sources new-issues baseline-issues fixed-issues exit-code
                          {:levels (zipmap (map :rule new-issues) (repeat :info))
                           :fail-level :info}
                          nil))
  ([sources new-issues baseline-issues fixed-issues exit-code policy rule->tier]
   (print-baseline-report sources new-issues baseline-issues fixed-issues exit-code policy rule->tier []))
  ([sources new-issues baseline-issues fixed-issues exit-code policy rule->tier unreadable]
   (let [abs-dirs (absolute-dirs sources)
         new-sorted (->> new-issues
                         (sort-by str)
                         vec)
         baseline-sorted (->> baseline-issues
                              (sort-by str)
                              vec)
         fixed-sorted (->> fixed-issues
                           (sort-by str)
                           vec)
         tier? (boolean rule->tier)
         blocking-pred #(severity/blocking? policy (:rule %))
         output (cond-> {:source-dirs abs-dirs
                         :new-issues (if tier? (with-tier new-sorted rule->tier) new-sorted)
                         :baseline-issues (if tier? (with-tier baseline-sorted rule->tier) baseline-sorted)
                         :fixed-issues (if tier? (with-tier fixed-sorted rule->tier) fixed-sorted)
                         :exit-code exit-code
                         :blocking-count (->> new-sorted
                                              (filter blocking-pred)
                                              count)
                         :warning-count (->> new-sorted
                                             (remove blocking-pred)
                                             count)}
                  (seq unreadable) (assoc :unreadable-files
                                          (mapv #(with-absolute-file-path (-> sources first :path fs/file-system-of) %)
                                                unreadable)))]
     (println (pr-str output)))))
