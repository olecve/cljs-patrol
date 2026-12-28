(ns cljs-patrol.groups.docstrings-test
  (:require
   [cljs-patrol.core :as core]
   [cljs-patrol.disk :as disk]
   [cljs-patrol.group :as group]
   [cljs-patrol.groups.docstrings :as docstrings]
   [cljs-patrol.temp-project :as temp-project]
   [clojure.string :as str]
   [clojure.test :refer [deftest is testing]]))

(def ^:private fixture-dir "test-projects/docstrings-app/src/myapp")

(defn- kws [items]
  (->> items
       (map :kw)
       set))

(deftest analyze-fixture-test
  (let [{:keys [group-results]} (core/run (disk/typed-path fixture-dir) [docstrings/group])
        result (first group-results)
        summary-kws (kws (:docstring-summary result))
        indent-kws (kws (:docstring-indentation result))
        whitespace-kws (kws (:docstring-leading-trailing-whitespace result))]

    (testing "summary rule flags missing period"
      (is (contains? summary-kws :myapp.core/summary-fail-no-period)))

    (testing "summary rule flags second sentence on same line as first"
      (is (contains? summary-kws :myapp.core/summary-fail-extra-prose)))

    (testing "summary rule ignores single-line docstrings missing a period"
      (is (not (contains? summary-kws :myapp.core/single-line-no-period))))

    (testing "summary rule passes well-formed multi-line docstring"
      (is (not (contains? summary-kws :myapp.core/good-multiline))))

    (testing "summary rule does not flag '?' inside Clojure identifiers"
      (is (not (contains? summary-kws :myapp.core/identifier-with-question-mark))))

    (testing "summary rule does not flag name-title abbreviations (Mr., Dr., etc.)"
      (is (not (contains? summary-kws :myapp.core/pass-name-title-abbreviation))))

    (testing "summary rule does not flag place-name abbreviations (St., etc.)"
      (is (not (contains? summary-kws :myapp.core/pass-place-abbreviation))))

    (testing "summary rule still flags transitional abbreviations (e.g., i.e.)"
      (is (contains? summary-kws :myapp.core/fail-eg-transition)))

    (testing "summary rule flags run-ons with a closing bracket between sentences"
      (is (contains? summary-kws :myapp.core/fail-parenthetical-run-on)))

    (testing "summary rule accepts ':' as terminator for list-introducing summaries"
      (is (not (contains? summary-kws :myapp.core/pass-colon-summary))))

    (testing "indentation rule flags shallow continuation lines"
      (is (contains? indent-kws :myapp.core/indent-fail)))

    (testing "indentation rule passes aligned continuation lines"
      (is (not (contains? indent-kws :myapp.core/good-multiline))))

    (testing "indentation rule expands tabs before counting columns"
      (is (not (contains? indent-kws :myapp.core/indent-pass-tab))
          "a hard tab on a continuation line should satisfy the 2-column expectation"))

    (testing "leading/trailing rule flags leading whitespace"
      (is (contains? whitespace-kws :myapp.core/whitespace-fail-leading)))

    (testing "leading/trailing rule flags trailing whitespace"
      (is (contains? whitespace-kws :myapp.core/whitespace-fail-trailing)))

    (testing "docstring starting with newline is reported once, not double-counted"
      (is (contains? whitespace-kws :myapp.core/whitespace-leading-newline))
      (is (not (contains? indent-kws :myapp.core/whitespace-leading-newline))
          "indentation should be suppressed when leading-whitespace already fires"))

    (testing "private vars are also checked"
      (is (contains? summary-kws :myapp.core/private-meta))
      (is (contains? summary-kws :myapp.core/private-defn-dash)))

    (testing "compliant private docstrings pass"
      (is (not (contains? summary-kws :myapp.core/compliant-private)))
      (is (not (contains? indent-kws :myapp.core/compliant-private))))

    (testing "def with no third arg treats the string as a value, not a docstring"
      (is (not (contains? summary-kws :myapp.core/value-only))))

    (testing "def with three args recognizes the docstring"
      (is (not (contains? summary-kws :myapp.core/documented-value))
          "compliant docstring should not flag"))

    (testing "defmulti docstring is checked"
      (is (not (contains? summary-kws :myapp.core/dispatcher))
          "compliant defmulti docstring should not flag"))

    (testing "defprotocol outer docstring is checked"
      (is (not (contains? summary-kws :myapp.core/Greeter))
          "compliant outer protocol docstring should not flag"))

    (testing "defprotocol method docstrings are also checked"
      (is (contains? summary-kws :myapp.core/greet)
          "method with bad summary should be flagged"))

    (testing "compliant defprotocol method docstrings pass"
      (is (not (contains? summary-kws :myapp.core/farewell))))

    (testing "defmacro docstrings are checked"
      (is (not (contains? summary-kws :myapp.core/pass-defmacro))))

    (testing "multi-arity defn docstrings are extracted correctly"
      (is (not (contains? summary-kws :myapp.core/pass-multi-arity))))

    (testing "attr-map between docstring and arglist does not break detection"
      (is (not (contains? summary-kws :myapp.core/pass-attr-map-after-doc))))

    (testing "blank lines inside docstring are not flagged for under-indentation"
      (is (not (contains? indent-kws :myapp.core/pass-blank-line-mid-doc))))))

(deftest analyze-filters-by-type-test
  (testing "analyze partitions usages into the three rule buckets"
    (let [usages [{:type :docstring-summary
                   :kw :a/x
                   :file "f"
                   :row 1}
                  {:type :docstring-indentation
                   :kw :a/y
                   :file "f"
                   :row 2}
                  {:type :docstring-leading-trailing-whitespace
                   :kw :a/z
                   :file "f"
                   :row 3}]
          result (group/analyze docstrings/group {:usages usages})]
      (is (= [:a/x] (->> result
                         :docstring-summary
                         (map :kw))))
      (is (= [:a/y] (->> result
                         :docstring-indentation
                         (map :kw))))
      (is (= [:a/z] (->> result
                         :docstring-leading-trailing-whitespace
                         (map :kw)))))))

(deftest failed?-test
  (testing "docstring rules never block CI by themselves"
    (is (not (group/failed? docstrings/group
                            {:docstring-summary [{:kw :a/x}]
                             :docstring-indentation [{:kw :a/y}]
                             :docstring-leading-trailing-whitespace [{:kw :a/z}]})))))

(deftest summary-lines-test
  (let [lines (group/summary-lines docstrings/group
                                   {:docstring-summary [{:kw :a/x}]
                                    :docstring-indentation [{:kw :a/y} {:kw :a/z}]
                                    :docstring-leading-trailing-whitespace []
                                    :docstring-repeats-name [{:kw :a/w}]})]
    (is (= 4 (count lines)))
    (is (= 1 (second (nth lines 0))))
    (is (= 2 (second (nth lines 1))))
    (is (= 0 (second (nth lines 2))))
    (is (= 1 (second (nth lines 3))))))

(defn- repeats-name
  "Analyze `lines` as the only file of a project, and return the vars docstring-repeats-name flags."
  [lines]
  (->> (temp-project/run-group docstrings/group {"app/core.cljs" (str/join "\n" (cons "(ns app.core)" lines))})
       :results
       :docstring-repeats-name
       (mapv :kw)))

(deftest docstring-saying-only-its-name-is-flagged
  (is (= [:app.core/get-user-data :app.core/user-name :app.core/valid? :app.core/save! :app.core/entries
          :app.core/timeout-ms :app.core/update-project! :app.core/watch-boxes :app.core/entry-count
          :app.core/user-id :app.core/-render]
         (repeats-name ["(defn get-user-data \"Gets user data.\" [])"
                        "(defn user-name \"Return the user's name.\" [])"
                        "(defn valid? \"True when valid.\" [])"
                        "(defn save! \"Saves.\" [])"
                        "(defn entries \"Returns the entries.\" [])"
                        "(def timeout-ms \"Timeout in ms.\" 500)"
                        "(defn update-project! \"Updates and returns the project.\" [])"
                        "(defn watch-boxes \"Watches boxes.\" [])"
                        "(defn entry-count \"Counts entries.\" [])"
                        "(defn user-id \"User ids.\" [])"
                        "(defprotocol Renderable \"Things that draw.\" (-render [this] \"Render.\"))"]))
      "every word left after filler is word of name, plurals folded"))

(deftest six-word-docstring-with-hyphen-reports-name
  (let [findings (repeats-name ["(def checkout-flow-sub-steps \"The sub-steps of the checkout flow.\" [])"])]
    (is (= [:app.core/checkout-flow-sub-steps] findings))))

(deftest seven-word-docstring-with-hyphen-is-left-alone
  (let [findings (repeats-name ["(def checkout-flow-sub-steps \"The sub-steps of the full checkout flow.\" [])"
                                "(def full-checkout-flow-sub-steps \"The sub-steps of the full checkout flow.\" [])"])]
    (is (empty? findings))))

(deftest unicode-hyphen-joins-words-at-limit
  (doseq [hyphen ["\u2010" "\u2011"]]
    (is (= [:app.core/checkout-flow-sub-steps]
           (repeats-name [(str "(def checkout-flow-sub-steps \"The sub" hyphen "steps of the checkout flow.\" [])")]))
        hyphen)))

(deftest en-dash-separates-words-at-limit
  (let [findings (repeats-name ["(def checkout-flow-sub-steps \"The sub–steps of the checkout flow.\" [])"])]
    (is (empty? findings))))

(deftest double-hyphen-separates-words-at-limit
  (let [findings (repeats-name ["(def checkout-flow-sub-steps \"The sub--steps of the checkout flow.\" [])"])]
    (is (empty? findings))))

(deftest docstring-adding-to-its-name-is-left-alone
  (is (empty? (repeats-name ["(defn valid? \"True when the email has an at sign.\" [])"
                             "(defn retry \"Retries once.\" [])"
                             "(defn get-user \"Gets it.\" [])"
                             "(defn get-user-data \"Gets the user data for the user and the data.\" [])"
                             "(defn get-user-data"
                             "  \"Gets user data."
                             "  User data.\""
                             "  [])"
                             "(def user-name \"user\")"
                             "(defn user-name \"User name に応じて.\" [])"
                             "(defn user-id \"`user-id`.\" [])"
                             "(defn min-max \"Min <= max.\" [])"]))
      "word name lacks in any script, nothing left after filler, over six words, more lines, value string, code or operator"))
