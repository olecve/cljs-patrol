(ns cljs-patrol.reporters.edn-test
  (:require
   [cljs-patrol.disk :as disk]
   [cljs-patrol.groups.re-frame :as re-frame]
   [cljs-patrol.reporters.edn :as edn-reporter]
   [cljs-patrol.severity :as severity]
   [clojure.edn :as edn]
   [clojure.string :as str]
   [clojure.test :refer [deftest is testing]]))

(def ^:private kw-item {:kw :my-ns/sub
                        :file "src/subs.cljs"
                        :row 3
                        :type :sub})

(deftest print-report-test
  (let [run-results [{:source-dir (disk/path "src")
                      :group-results [{:unused-subs [kw-item]
                                       :unused-events []
                                       :phantom-subs []
                                       :phantom-events []
                                       :duplicate-subs []
                                       :duplicate-events []
                                       :deprecated-effects []
                                       :dynamic-sites []}]}]
        output (with-out-str
                 (edn-reporter/print-report [re-frame/group] [(disk/typed-path "src")] run-results))
        parsed (edn/read-string output)]

    (testing "output is valid EDN"
      (is (map? parsed)))

    (testing "contains source-dirs"
      (is (contains? parsed :source-dirs))
      (is (vector? (:source-dirs parsed))))

    (testing "contains results keyed by group-id"
      (is (contains? (:results parsed) :re-frame)))

    (testing "contains suggestions keyed by group-id"
      (is (contains? (:suggestions parsed) :re-frame)))

    (testing "contains docs urls keyed by group-id"
      (is (str/includes? (get-in parsed [:docs :re-frame :unused-subs]) "/docs/rules/re-frame.md#unused-subscriptions")))

    (testing "result items have absolute file paths"
      (let [items (get-in parsed [:results :re-frame :unused-subs])]
        (is (= 1 (count items)))
        (is (-> items first :file disk/path .isAbsolute))))

    (testing "suggestions contain expected keys"
      (let [suggs (get-in parsed [:suggestions :re-frame])]
        (is (contains? suggs :unused-subs))
        (is (contains? suggs :phantom-events))))))

(deftest print-report-merges-multiple-dirs-test
  (let [item-a {:kw :a/sub
                :file "src/a.cljs"
                :row 1
                :type :sub}
        item-b {:kw :b/sub
                :file "src/b.cljs"
                :row 2
                :type :sub}
        run-results [{:source-dir (disk/path "src")
                      :group-results [{:unused-subs [item-a]
                                       :unused-events []
                                       :phantom-subs []
                                       :phantom-events []
                                       :duplicate-subs []
                                       :duplicate-events []
                                       :deprecated-effects []
                                       :dynamic-sites []}]}
                     {:source-dir (disk/path "other")
                      :group-results [{:unused-subs [item-b]
                                       :unused-events []
                                       :phantom-subs []
                                       :phantom-events []
                                       :duplicate-subs []
                                       :duplicate-events []
                                       :deprecated-effects []
                                       :dynamic-sites []}]}]
        output (with-out-str
                 (edn-reporter/print-report [re-frame/group] [(disk/typed-path "src") (disk/typed-path "other")] run-results))
        parsed (edn/read-string output)]

    (testing "merges unused-subs from multiple source dirs"
      (let [items (get-in parsed [:results :re-frame :unused-subs])]
        (is (= 2 (count items)))))))

(deftest print-baseline-report-test
  (let [new-issues #{{:rule :unused-subs
                      :key :app/new}}
        baseline-issues #{{:rule :unused-subs
                           :key :app/old}}
        fixed-issues #{{:rule :unused-subs
                        :key :app/gone}}
        output (with-out-str
                 (edn-reporter/print-baseline-report [(disk/typed-path "src")] new-issues baseline-issues
                                                     fixed-issues 1))
        parsed (edn/read-string output)]
    (is (= 1 (:exit-code parsed)))
    (is (= 1 (count (:new-issues parsed))))
    (is (= 1 (count (:baseline-issues parsed))))
    (is (= 1 (count (:fixed-issues parsed))))
    (is (vector? (:source-dirs parsed)))
    (is (= 1 (:blocking-count parsed))
        "default baseline counts all new issues as blocking")
    (is (= 0 (:warning-count parsed)))))

(deftest print-baseline-report-with-levels
  (let [new-issues #{{:rule :duplicate-subs
                      :key :app/bug}
                     {:rule :unused-subs
                      :key :app/cleanup}}
        rule->tier {:duplicate-subs :bugs
                    :unused-subs :cleanup}
        output (with-out-str
                 (edn-reporter/print-baseline-report
                  [(disk/typed-path "src")] new-issues #{} #{} 1
                  (severity/policy [re-frame/group] {:rules {:unused-subs :warning}} {} false) rule->tier))
        parsed (edn/read-string output)]
    (is (= 1 (:blocking-count parsed))
        "new error counts as blocking")
    (is (= 1 (:warning-count parsed))
        "new warning stays below threshold")
    (is (every? :tier (:new-issues parsed))
        "issues are annotated with :tier")))

(deftest print-report-with-levels
  (let [run-results [{:source-dir (disk/path "src")
                      :group-results [{:duplicate-subs [{:kw :app/dup
                                                         :type :sub
                                                         :file "a.cljs"
                                                         :row 1
                                                         :tier :bugs}]
                                       :unused-subs [{:kw :app/unused
                                                      :type :sub
                                                      :file "b.cljs"
                                                      :row 2
                                                      :tier :cleanup}]
                                       :unused-events []
                                       :phantom-subs []
                                       :phantom-events []
                                       :duplicate-events []
                                       :deprecated-effects []
                                       :dynamic-sites []}]}]
        output (with-out-str
                 (edn-reporter/print-report [re-frame/group] [(disk/typed-path "src")] run-results
                                            (severity/policy [re-frame/group] {:rules {:unused-subs :warning}} {} false)))
        parsed (edn/read-string output)]
    (is (= 1 (:blocking-count parsed)))
    (is (= 1 (:warning-count parsed)))))

(deftest default-plain-counts-only-default-errors-as-blocking
  (let [results [{:group-results [{:unused-subs [kw-item]
                                   :phantom-subs [kw-item]
                                   :dynamic-sites [{:form "(dispatch [event])"
                                                    :file "src/view.cljs"
                                                    :row 1}]}]}]
        report (edn/read-string
                (with-out-str (edn-reporter/print-report [re-frame/group] [(disk/typed-path "src")] results)))]
    (is (= 1 (:blocking-count report))
        "default error alone counts as blocking")
    (is (= 2 (:warning-count report))
        "default warning and info count as nonblocking")
    (is (= {:unused-subs [(assoc kw-item :file (-> kw-item :file disk/path .toAbsolutePath str))]
            :phantom-subs [(assoc kw-item :file (-> kw-item :file disk/path .toAbsolutePath str))]
            :dynamic-sites [{:form "(dispatch [event])"
                             :file (str (.toAbsolutePath (disk/path "src/view.cljs")))
                             :row 1}]}
           (get-in report [:results :re-frame]))
        "plain findings retain exact shape without level labels")))

(deftest baseline-partitions-have-no-finding-level-labels
  (let [new {:rule :dynamic-sites
             :file "view.cljs"
             :line 1
             :form "(dispatch [event])"}
        present (assoc new :line 2)
        fixed (assoc new :line 3)
        policy (severity/policy [re-frame/group] {} {} true)
        report (edn/read-string
                (with-out-str
                  (edn-reporter/print-baseline-report [(disk/typed-path "src")] #{new} #{present} #{fixed} 1
                                                      policy (severity/collect-rule->tier [re-frame/group]))))]
    (is (= [(assoc new :tier nil)] (:new-issues report))
        "new partition retains exact identity shape without level label")
    (is (= [(assoc present :tier nil)] (:baseline-issues report))
        "present partition retains exact identity shape without level label")
    (is (= [(assoc fixed :tier nil)] (:fixed-issues report))
        "fixed partition retains exact identity shape without level label")
    (is (= [1 0] ((juxt :blocking-count :warning-count) report))
        "baseline totals count only new findings")))
