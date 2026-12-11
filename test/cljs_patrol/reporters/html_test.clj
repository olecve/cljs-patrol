(ns cljs-patrol.reporters.html-test
  (:require
   [cljs-patrol.baseline :as baseline]
   [cljs-patrol.disk :as disk]
   [cljs-patrol.groups.a11y :as a11y]
   [cljs-patrol.groups.re-frame :as re-frame]
   [cljs-patrol.memory-fs :as memory-fs]
   [cljs-patrol.reporters.html :as html]
   [cljs-patrol.severity :as severity]
   [clojure.string :as str]
   [clojure.test :refer [deftest is testing]]))

(def ^:private key->title #'html/key->title)
(def ^:private infer-columns #'html/infer-columns)
(def ^:private aggregate-sections #'html/aggregate-sections)

(deftest key->title-test
  (is (= "Unused subs" (key->title :unused-subs)))
  (is (= "Phantom events" (key->title :phantom-events)))
  (is (= "Dynamic sites" (key->title :dynamic-sites))))

(deftest infer-columns-test
  (testing "form items use form/file/line columns"
    (is (= [:form :file :line]
           (infer-columns [{:form "(rf/dispatch [::ev])"
                            :file "f.cljs"
                            :row 1}]))))

  (testing "kw items use keyword/file/line columns"
    (is (= [:keyword :file :line]
           (infer-columns [{:kw :my/sub
                            :file "f.cljs"
                            :row 1}]))))

  (testing "a section gains a Fix column when some item carries a hint"
    (is (= [:form :file :line :hint]
           (infer-columns [{:form "(rf/dispatch [::ev])"
                            :file "f.cljs"
                            :row 1
                            :hint "Do the thing."}]))
        "hinted findings get somewhere to show the fix")
    (is (= [:form :file :line :hint]
           (infer-columns [{:form "(a)"
                            :file "f.cljs"
                            :row 1}
                           {:form "(b)"
                            :file "f.cljs"
                            :row 2
                            :hint "Do the thing."}]))
        "one hinted item is enough, since the column is per section")
    (is (= [:keyword :file :line]
           (infer-columns [{:kw :my/sub
                            :file "f.cljs"
                            :row 1}]))
        "groups that attach no hint keep the narrower table")))

(def ^:private kw-item {:kw :my-ns/sub
                        :file "src/subs.cljs"
                        :row 3
                        :type :sub})
(def ^:private form-item {:form "(rf/dispatch [::ev])"
                          :file "src/views.cljs"
                          :row 7})

(deftest aggregate-sections-test
  (let [run-results [{:source-dir (disk/path "src")
                      :group-results [{:unused-subs [kw-item]
                                       :dynamic-sites [form-item]}]}]
        sections (aggregate-sections re-frame/group 0 run-results)]

    (testing "one section per sequential key"
      (is (= 2 (count sections))))

    (testing "kw section has correct structure"
      (let [s (->> sections
                   (filter #(= "Unused subs" (:title %)))
                   first)]
        (is (some? s))
        (is (= [:keyword :file :line] (:columns s)))
        (is (= [kw-item] (:items s)))))

    (testing "form section has correct structure"
      (let [s (->> sections
                   (filter #(= "Dynamic sites" (:title %)))
                   first)]
        (is (some? s))
        (is (= [:form :file :line] (:columns s)))
        (is (= [form-item] (:items s)))))

    (testing "sections include suggestion descriptions"
      (let [s (->> sections
                   (filter #(= "Unused subs" (:title %)))
                   first)]
        (is (str/includes? (:description s) "reg-sub"))
        (is (str/includes? (:description s) "Docs: https://github.com/olecve/cljs-patrol/blob/")
            "description carries docs link")))))

(deftest write-report-test
  (with-open [file-system (memory-fs/unix)]
    (let [run-results [{:source-dir (memory-fs/path file-system "src")
                        :group-results [{:unused-subs [kw-item]
                                         :unused-events []
                                         :phantom-subs []
                                         :phantom-events []
                                         :duplicate-subs []
                                         :duplicate-events []
                                         :deprecated-effects []
                                         :dynamic-sites []}]}]
          tmp-file (memory-fs/path file-system "/work/report.html")]
      (html/write-report [re-frame/group] run-results tmp-file)
      (let [content (memory-fs/read-text tmp-file)]
        (testing "produces HTML document"
          (is (str/includes? content "<!DOCTYPE html>")))
        (testing "includes group name"
          (is (str/includes? content "Re-frame")))
        (testing "includes keyword from result"
          (is (str/includes? content ":my-ns/sub")))))))

(deftest reports-print-source-folders-as-typed
  (with-open [file-system (memory-fs/unix)]
    (let [run-results [{:source-dir (memory-fs/path file-system "src")
                        :source-text "src/"
                        :group-results [{:unused-subs []}]}
                       {:source-dir (memory-fs/path file-system "test")
                        :source-text "test//"
                        :group-results [{:unused-subs []}]}]
          report-file (memory-fs/path file-system "/work/report.html")
          baseline-file (memory-fs/path file-system "/work/baseline-report.html")]
      (html/write-report [re-frame/group] run-results report-file)
      (html/write-baseline-report [re-frame/group] run-results baseline-file #{} 0)
      (is (str/includes? (memory-fs/read-text report-file) " | Analyzed: src/, test//")
          "report header keeps typed text")
      (is (str/includes? (memory-fs/read-text baseline-file) " | Analyzed: src/, test//")
          "baseline report header keeps typed text"))))

(deftest write-report-opens-only-sections-with-findings
  (with-open [file-system (memory-fs/unix)]
    (let [run-results [{:source-dir (memory-fs/path file-system "src")
                        :source-text "src"
                        :group-results [{:unused-subs [kw-item]
                                         :unused-events []}]}]
          report-file (memory-fs/path file-system "/work/report.html")]
      (html/write-report [re-frame/group] run-results report-file)
      (is (= ["<details open>" "<details>"] (re-seq #"<details[^>]*>" (memory-fs/read-text report-file)))
          "section with findings open, empty one closed"))))

(deftest write-baseline-report-reads-identities-against-first-source-dir
  (with-open [file-system (memory-fs/unix)]
    (let [item {:type :deprecated
                :effect ":dispatch-n"
                :form ":dispatch-n"
                :file "src/events.cljs"
                :row 1}
          run-results [{:source-dir (memory-fs/path file-system "src")
                        :source-text "src"
                        :group-results [{:deprecated-effects [item]}]}
                       {:source-dir (memory-fs/path file-system "test")
                        :source-text "test"
                        :group-results [{:deprecated-effects []}]}]
          report-file (memory-fs/path file-system "/work/report.html")]
      (html/write-baseline-report [re-frame/group] run-results report-file
                                  #{{:rule :deprecated-effects
                                     :effect ":dispatch-n"
                                     :file "events.cljs"
                                     :line 1}}
                                  0)
      (is (str/includes? (memory-fs/read-text report-file) "class=\"new-issue\"")
          "finding relative to first source dir matches new identity"))))

(deftest write-baseline-report-of-empty-run-results
  (with-open [file-system (memory-fs/unix)]
    (let [report-file (memory-fs/path file-system "/work/report.html")]
      (html/write-baseline-report [re-frame/group] [] report-file #{} 0)
      (is (str/includes? (memory-fs/read-text report-file) "cljs-patrol report (baseline)")
          "empty run results give report"))))

(deftest write-report-writes-lone-surrogate-as-question-mark
  (with-open [file-system (memory-fs/unix)]
    (let [run-results [{:source-dir (memory-fs/path file-system "src")
                        :source-text "src"
                        :group-results [{:dynamic-sites [{:form "(rf/dispatch [x\uD83D])"
                                                          :file "src/a.cljs"
                                                          :row 1}]}]}]
          report-file (memory-fs/path file-system "/work/report.html")]
      (html/write-report [re-frame/group] run-results report-file)
      (is (str/includes? (memory-fs/read-text report-file) "(rf/dispatch [x?])")
          "lone surrogate written as ?, as clojure.java.io/writer writes it")
      (is (str/includes? (memory-fs/read-text report-file) "vscode://file//work/src/a.cljs:1")
          "link holds absolute path on file system of report"))))

(deftest write-baseline-report-test
  (with-open [file-system (memory-fs/unix)]
    (let [new-item {:kw :app/new-sub
                    :type :sub
                    :file "src/new.cljs"
                    :row 1}
          old-item {:kw :app/old-sub
                    :type :sub
                    :file "src/old.cljs"
                    :row 2}
          run-results [{:source-dir (memory-fs/path file-system "src")
                        :group-results [{:unused-subs [new-item old-item]
                                         :unused-events []
                                         :phantom-subs []
                                         :phantom-events []
                                         :duplicate-subs []
                                         :duplicate-events []
                                         :deprecated-effects []
                                         :dynamic-sites []}]}]
          new-ids #{{:rule :unused-subs
                     :key :app/new-sub}}
          tmp-file (memory-fs/path file-system "/work/report.html")]
      (html/write-baseline-report [re-frame/group] run-results tmp-file new-ids 3)
      (let [content (memory-fs/read-text tmp-file)]
        (is (str/includes? content "new-issue")
            "marks new issues with CSS class")
        (is (str/includes? content "baseline-issue")
            "marks baseline issues with CSS class")
        (is (str/includes? content "baseline")
            "includes baseline in title")
        (is (str/includes? content "3 baseline issues no longer present")
            "shows fixed count banner")))))

(deftest write-report-marks-blocking-test
  (with-open [file-system (memory-fs/unix)]
    (let [run-results [{:source-dir (memory-fs/path file-system "src")
                        :group-results [{:unused-subs [kw-item]
                                         :unused-events []
                                         :phantom-subs []
                                         :phantom-events []
                                         :duplicate-subs []
                                         :duplicate-events []
                                         :deprecated-effects []
                                         :dynamic-sites []}]}]
          tmp-file (memory-fs/path file-system "/work/report.html")]
      (html/write-report [re-frame/group] run-results tmp-file
                         (severity/policy [re-frame/group] {} {} false))
      (let [content (memory-fs/read-text tmp-file)]
        (is (str/includes? content "BLOCKING")
            "blocking badge present")))))

(deftest write-baseline-report-with-levels
  (with-open [file-system (memory-fs/unix)]
    (let [run-results [{:source-dir (memory-fs/path file-system "src")
                        :group-results [{:unused-subs [{:kw :app/new-sub
                                                        :type :sub
                                                        :file "src/new.cljs"
                                                        :row 1}]
                                         :unused-events []
                                         :phantom-subs []
                                         :phantom-events []
                                         :duplicate-subs []
                                         :duplicate-events []
                                         :deprecated-effects []
                                         :dynamic-sites []}]}]
          new-ids #{{:rule :unused-subs
                     :key :app/new-sub}}
          tmp-file (memory-fs/path file-system "/work/report.html")]
      (html/write-baseline-report [re-frame/group] run-results tmp-file
                                  new-ids 0
                                  (severity/policy [re-frame/group] {} {} true))
      (let [content (memory-fs/read-text tmp-file)]
        (is (str/includes? content "BLOCKING")
            "blocking badge applied in baseline HTML")
        (is (str/includes? content "1 blocking, 0 warnings")
            "tier summary panel shown")))))

(deftest html-badges-follow-level-and-fail-level
  (with-open [file-system (memory-fs/unix)]
    (let [report-file (memory-fs/path file-system "/work/levels.html")
          results [{:source-dir (memory-fs/path file-system "src")
                    :group-results [{:unused-subs [kw-item]}]}]
          new-ids #{{:rule :unused-subs
                     :key :my-ns/sub}}]
      (doseq [[level fail-level expected blocking] [[:info :info true 1]
                                                    [:warning :error false 0]
                                                    [:error :warning true 1]]
              :let [policy (severity/policy [re-frame/group] {:rules {:unused-subs level}
                                                              :fail-level fail-level}
                                            {} false)]]
        (html/write-report [re-frame/group] results report-file policy)
        (is (= expected (str/includes? (memory-fs/read-text report-file) ">BLOCKING<"))
            "plain html badge follows threshold")
        (html/write-baseline-report [re-frame/group] results report-file new-ids 0 policy)
        (is (= expected (str/includes? (memory-fs/read-text report-file) ">BLOCKING<"))
            "new baseline finding badge follows threshold")
        (is (str/includes? (memory-fs/read-text report-file) (str "New: " blocking " blocking"))
            "baseline summary always shows blocking count")
        (html/write-baseline-report [re-frame/group] results report-file #{} 0 policy)
        (is (not (str/includes? (memory-fs/read-text report-file) ">BLOCKING<"))
            "present baseline finding has no blocking badge"))
      (html/write-report [re-frame/group] results report-file)
      (is (str/includes? (memory-fs/read-text report-file) ">BLOCKING<")
          "default plain run marks default error finding")
      (html/write-baseline-report [re-frame/group] results report-file new-ids 0)
      (is (str/includes? (memory-fs/read-text report-file) "New: 1 blocking, 0 warnings.")
          "default baseline run counts every new finding"))))

(deftest default-plain-html-info-has-no-blocking-badge
  (with-open [file-system (memory-fs/unix)]
    (let [report-file (memory-fs/path file-system "/work/levels.html")
          results [{:source-dir (memory-fs/path file-system "src")
                    :group-results [{:dynamic-sites [form-item]}]}]]
      (html/write-report [re-frame/group] results report-file)
      (is (not (str/includes? (memory-fs/read-text report-file) ">BLOCKING<"))
          "default plain info does not block"))))

(deftest default-baseline-html-info-blocks-when-new
  (with-open [file-system (memory-fs/unix)]
    (let [report-file (memory-fs/path file-system "/work/levels.html")
          base (memory-fs/path file-system "src")
          results [{:source-dir base
                    :group-results [{:dynamic-sites [form-item]}]}]
          identities #{(baseline/issue->identity :dynamic-sites form-item base)}]
      (html/write-baseline-report [re-frame/group] results report-file identities 0)
      (is (str/includes? (memory-fs/read-text report-file) ">BLOCKING<")
          "default baseline info blocks when new"))))

(deftest default-baseline-html-counts-rows-sharing-one-identity
  (with-open [file-system (memory-fs/unix)]
    (let [report-file (memory-fs/path file-system "/work/images.html")
          base (memory-fs/path file-system "src")
          items [{:file "src/views.cljs"
                  :row 7
                  :kw :img
                  :form "[:img]"}
                 {:file "src/views.cljs"
                  :row 9
                  :kw :img
                  :form "[:img]"}]
          identities (->> items
                          (map #(baseline/issue->identity :img-alt-missing % base))
                          set)]
      (is (= 1 (count identities))
          "image findings share one identity")
      (html/write-baseline-report [a11y/group]
                                  [{:source-dir base
                                    :group-results [{:img-alt-missing items}]}]
                                  report-file identities 0)
      (let [page (memory-fs/read-text report-file)]
        (is (= 2 (count (re-seq #"class=\"new-issue\"" page)))
            "both image rows are new")
        (is (str/includes? page "New: 2 blocking, 0 warnings.")
            "default summary counts rows sharing one identity")))))

(deftest mixed-new-and-present-html-summary-counts-only-new-rows
  (with-open [file-system (memory-fs/unix)]
    (let [report-file (memory-fs/path file-system "/work/levels.html")
          base (memory-fs/path file-system "src")
          identities #{(baseline/issue->identity :dynamic-sites form-item base)}]
      (doseq [[fail-level blocking warnings] [[:info 1 0] [:error 0 1]]
              :let [policy (severity/policy [re-frame/group] {:fail-level fail-level} {} true)]]
        (html/write-baseline-report [re-frame/group]
                                    [{:source-dir base
                                      :group-results [{:dynamic-sites [form-item (assoc form-item :row 9)]}]}]
                                    report-file identities 0 policy)
        (let [page (memory-fs/read-text report-file)]
          (is (= (= :info fail-level) (str/includes? page ">BLOCKING<"))
              "mixed section badge follows new finding threshold")
          (is (str/includes? page "Dynamic sites (2)")
              "section count includes new and present rows")
          (is (str/includes? page (str "New: " blocking " blocking, " warnings " warnings."))
              "full summary counts only new row"))))))

(deftest mixed-new-and-present-html-rows-retain-their-classes-and-cells
  (with-open [file-system (memory-fs/unix)]
    (let [report-file (memory-fs/path file-system "/work/levels.html")
          base (memory-fs/path file-system "src")
          identities #{(baseline/issue->identity :dynamic-sites form-item base)}]
      (html/write-baseline-report [re-frame/group]
                                  [{:source-dir base
                                    :group-results [{:dynamic-sites [form-item (assoc form-item :row 9)]}]}]
                                  report-file identities 0)
      (let [page (memory-fs/read-text report-file)
            rows (map rest (re-seq #"<tr class=\"(new-issue|baseline-issue)\">(.*?)</tr>" page))]
        (is (= [["new-issue"
                 (str "<td>(rf/dispatch [::ev])</td><td><a href=\"vscode://file/"
                      (.toAbsolutePath (memory-fs/path file-system (:file form-item)))
                      ":7\">src/views.cljs</a></td><td>7</td>")]
                ["baseline-issue"
                 (str "<td>(rf/dispatch [::ev])</td><td><a href=\"vscode://file/"
                      (.toAbsolutePath (memory-fs/path file-system (:file form-item)))
                      ":9\">src/views.cljs</a></td><td>9</td>")]]
               rows)
            "each row keeps its baseline class form file and line")))))

(deftest empty-rule-section-has-no-blocking-badge
  (with-open [file-system (memory-fs/unix)]
    (let [path (memory-fs/path file-system "/work/empty.html")]
      (html/write-report [re-frame/group] [{:group-results [{:unused-subs []}]}] path)
      (is (not (str/includes? (memory-fs/read-text path) ">BLOCKING<"))
          "empty default error section has no blocking finding"))))

(deftest baseline-html-classifies-findings-under-each-root
  (with-open [file-system (memory-fs/unix)]
    (let [src (memory-fs/path file-system "/work/src")
          test-root (memory-fs/path file-system "/work/test")
          item {:file "/work/test/view.cljs"
                :row 1
                :form "[:img]"}
          path (memory-fs/path file-system "/work/report.html")
          results [{:source-dir src
                    :group-results [{:dynamic-sites []}]}
                   {:source-dir test-root
                    :group-results [{:dynamic-sites [item]}]}]
          identities #{(baseline/issue->identity :dynamic-sites item test-root)}]
      (html/write-baseline-report [re-frame/group] results path identities 0)
      (let [page (memory-fs/read-text path)]
        (is (str/includes? page ">BLOCKING<")
            "new finding under second root gives blocking badge")
        (is (str/includes? page "class=\"new-issue\"")
            "row identity uses finding source root")))))
