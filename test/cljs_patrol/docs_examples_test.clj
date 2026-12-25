(ns cljs-patrol.docs-examples-test
  "Run every code block of the rule docs, so the docs cannot drift from the tool.

  A rule change that makes an example false fails the build until the docs agree, and a rule
  with no section fails it too. A rule's section opens with its key, then a block whose
  `;; flagged` part holds code the rule reports and whose `;; fix` part holds the same code
  rewritten, and a `**Left alone:**` block of code it does not report. Every other block runs
  as well: a config block must pass the config checks, and any other block holds labeled
  examples. Each example is one chunk, analyzed as a file of its own, so an example cannot
  lean on another. ADR 0004 records why the examples are tests and how a block splits into
  examples."
  (:require
   [cljs-patrol.core :as core]
   [cljs-patrol.group :as group]
   [cljs-patrol.severity :as severity]
   [cljs-patrol.temp-project :as temp-project]
   [clojure.edn :as edn]
   [clojure.java.io :as io]
   [clojure.string :as str]
   [clojure.test :refer [deftest is testing]]
   [rewrite-clj.node :as n]
   [rewrite-clj.parser :as p])
  (:import
   (java.io
    File)))

(def ^:private assemble-groups #'core/assemble-groups)

(def ^:private docs-config
  "Config the examples run under, for a rule that does nothing until it is configured, or an example left alone by it.
  An example calls `(field-label)`, which resolves to a var of the example's own namespace, and one wraps its
  control in `app.ui.field/field`, a label component."
  {:a11y {:label-components {'app.ui.field/field :label}
          :label-styles #{'example.core/field-label}}
   :focus-ring {:approved-shadows {'app.styles.focus-rings/primary-shadow #{'app.theme.button/shadow-brand-focused
                                                                            "#516bff"}}}
   :forbid-props [{:prop :aria-disabled
                   :disallowed-for #{:button 'app.ui.button/button}
                   :message "Use :disabled."}]})

(def ^:private default-requires
  "Aliases an example may use without writing its own ns form."
  (str "(:require [re-frame.core :as rf]"
       " [spade.core :refer [defclass defattrs defglobal defkeyframes]]"
       " [clojure.string :as str]"
       " [clojure.test :refer [deftest is testing]]"
       " [react-testing-library-cljs.reagent.render :refer [render!]]"
       " [react-testing-library-cljs.screen :as s]"
       " [app.styles.focus-rings :as focus-rings]"
       " [app.theme.button :as button-theme]"
       " [app.ui.button :as button]"
       " [my.ui :as ui]"
       " [my.ui.icons :as icons])"))

(defn- merge-configs
  "Merge configs: maps merge at every depth, vectors join, and any other later value wins."
  [& configs]
  (apply merge-with
         (fn merge-values [earlier later]
           (cond
             (and (map? earlier) (map? later)) (merge-with merge-values earlier later)
             (and (vector? earlier) (vector? later)) (into earlier later)
             :else later))
         configs))

(defn- comment-item
  "Read a comment that opens a line: a `;; config {…}` line gives config, any other comment is a label."
  [node]
  (let [text (-> (n/string node) (str/replace #"^;+\s*" "") str/trim)]
    (if (str/starts-with? text "config {")
      {:config (edn/read-string (subs text 7))}
      {:label text})))

(defn- example-items
  "Return the top-level forms of code as `{:row :end-row}`, and each comment that opens a line as a comment item."
  [code]
  (->> (p/parse-string-all code)
       n/children
       (keep (fn [node]
               (let [{:keys [row col end-row]} (meta node)]
                 (cond
                   (= :comment (n/tag node)) (when (= 1 col) (comment-item node))
                   (n/whitespace-or-comment? node) nil
                   :else {:end-row end-row
                          :row row}))))))

(defn- start-example
  [{:keys [groups pending-label]
    :as examples}
   {:keys [end-row row]}]
  (assoc examples
         :commented? (some? pending-label)
         :groups (conj groups {:end-row end-row
                               :label pending-label
                               :row row})
         :pending-label nil))

(defn- add-example-item
  "Add a comment or a form to the examples read so far.

  A comment marks the next form as the start of a labeled example. A form after a blank line
  starts a new example only when the current one has no label, since a label is what lets
  one example space out its forms."
  [{:keys [commented? groups pending-label]
    :as examples}
   {:keys [config end-row label row]
    :as item}]
  (let [previous-end (some-> groups peek :end-row)]
    (cond
      config (update examples :config merge-configs config)
      label (update examples :pending-label #(or % label))
      (or pending-label (nil? previous-end)) (start-example examples item)
      (and (not commented?) (< (inc previous-end) row)) (start-example examples item)
      :else (assoc-in examples [:groups (dec (count groups)) :end-row] end-row))))

(defn- labeled-examples
  "Split code into examples, and return `{:examples [{:code :label}] :config}`.

  `:label` is the comment that opens the example, or nil. `:config` merges the `;; config {…}`
  lines of the code, the config every example of the block runs under."
  [code]
  (let [lines (vec (str/split-lines code))
        {:keys [config groups]} (->> code
                                     example-items
                                     (reduce add-example-item {:groups []}))]
    {:config config
     :examples (for [{:keys [end-row label row]} groups]
                 {:code (->> (subvec lines (dec row) end-row)
                             (str/join "\n"))
                  :label label})}))

(defn- chunks
  "Split code into chunks of top-level forms, one chunk per example.

  A comment that opens a line starts a new example, which runs on until the next such
  comment, blank lines and all, so an example of two forms can space them out. An example
  that opens with no comment ends at a blank line. Read with the parser rather than split on
  lines, so a blank line inside a form, a docstring's paragraph break, stays in its chunk.
  Code that does not parse throws."
  [code]
  (->> code labeled-examples :examples (map :code)))

(defn- symbol-names
  "Return the names of every symbol in node."
  [node]
  (->> (tree-seq n/inner? n/children node)
       (keep #(when (= :token (n/tag %))
                (let [value (n/sexpr %)]
                  (when (symbol? value) (name value)))))
       set))

(defn- defined-name
  "Return the name a `def`-like form defines, or nil."
  [node]
  (when (= :list (n/tag node))
    (let [[head defined] (remove n/whitespace-or-comment? (n/children node))]
      (when (and (some-> head n/sexpr symbol?)
                 (str/starts-with? (name (n/sexpr head)) "def")
                 (some-> defined n/sexpr symbol?))
        (name (n/sexpr defined))))))

(defn- unrelated-parts
  "Return the parts of an example, split at blank lines between top-level forms, that use no name an earlier part defines.

  An example that spans a blank line shows forms that lean on each other, such as a component and the
  button that renders it; a part that leans on nothing is another example missing its own comment."
  [code]
  (let [forms (->> (p/parse-string-all code)
                   n/children
                   (remove n/whitespace-or-comment?))
        parts (reduce (fn [parts form]
                        (let [previous-end (some-> parts peek peek meta :end-row)]
                          (if (and previous-end (< (inc previous-end) (:row (meta form))))
                            (conj parts [form])
                            (conj (pop parts) (conj (or (peek parts) []) form)))))
                      [[]]
                      forms)]
    (->> (map vector parts (reductions into #{} (map #(keep defined-name %) parts)))
         rest
         (remove (fn [[part defined]] (some defined (mapcat symbol-names part))))
         (map (fn [[part _]] (->> part
                                  (map n/string)
                                  (str/join "\n")))))))

(defn- fenced-blocks
  "Return the fenced `clojure` and `edn` blocks, with an optional file type that defaults to cljs."
  [text]
  (for [[_ lang file-type code] (re-seq #"(?s)```(clojure|edn)(?:[ \t]+(clj|cljs|cljc))?[ \t]*\n(.*?)```" text)]
    {:code code
     :file-type (or file-type "cljs")
     :lang lang}))

(defn- code-blocks [text]
  (->> text
       fenced-blocks
       (filter #(= "clojure" (:lang %)))))

(defn- block-examples [block code]
  (->> code
       chunks
       (map #(assoc block :code %))))

(defn- heading-anchor
  "Return the anchor GitHub gives a heading."
  [heading]
  (-> heading
      str/lower-case
      (str/replace #"[^\p{L}\p{N}_\- ]" "")
      (str/replace " " "-")))

(defn- rule-sections
  "Return {:rule :anchor :config :flagged :fix :left-alone :links :opt-in?} for every rule section of a docs page.

  A section is the text under one heading; it is a rule's when it holds a key line."
  [text]
  (for [section (rest (str/split text #"(?m)^#+ "))
        :let [rule (some->> section (re-find #"(?m)^`([^`]+)` ·") second keyword)
              example (first (code-blocks section))
              left-alone (some->> (str/split section #"(?m)^\*\*Left alone:\*\*$" 2) second code-blocks first)
              [_ flagged fix] (when example (re-find #"(?s);; flagged\n(.*?)(?:;; fix\n(.*))?$" (:code example)))]
        :when rule]
    {:rule rule
     :anchor (-> section str/split-lines first heading-anchor)
     :config (merge-configs
              (some-> example :code labeled-examples :config)
              (some-> left-alone :code labeled-examples :config))
     :flagged (when flagged (block-examples example (str ";; flagged\n" flagged)))
     :fix (when fix (block-examples example (str ";; fix\n" fix)))
     :left-alone (when left-alone (block-examples left-alone (:code left-alone)))
     :links (->> (str/split section #"\n```" 2) first (re-seq #"\]\(#([^)]+)\)") (map second))
     :opt-in? (boolean (re-find #"\A[^\n]*\n\n`[^`]+` ·[^\n]*(?:\n[^\n]+)*\n\n\*\*Opt-in\.\*\* \S[^\n]{9}" section))}))

(defn- anchors
  "Return the anchors GitHub gives the headings of a page."
  [text]
  (->> (re-seq #"(?m)^#+ (.*)$" text)
       (map (fn [[_ heading]] (heading-anchor heading)))
       set))

(defn- findings
  "Analyze code as the only file of a project, and return the finding count of `rules` and what the run warned."
  [rule-groups rules {:keys [code file-type page-name config]}]
  (let [extension (str "." file-type)
        applicable (filter #(contains? (group/file-extensions %) extension) rule-groups)
        policy (severity/policy (assemble-groups {} false) config {} false)]
    (when (empty? applicable)
      (throw (ex-info (str page-name ": " extension " example has no group that reads " extension ":\n" code)
                      {:file-type file-type
                       :page-name page-name})))
    (let [runs (for [rule-group applicable
                     :let [test-ns? (= :tests (group/group-id rule-group))
                           ns-name (if test-ns? "example.core-test" "example.core")
                           source (if (str/starts-with? code "(ns ")
                                    code
                                    (str "(ns " ns-name " " default-requires ")\n\n" code "\n"))
                           {:keys [results errors]} (temp-project/run-group
                                                     rule-group
                                                     {(str (if test-ns? "core_test" "core") extension) source})]]
                 {:count (->> rules
                              (remove (severity/off-rules policy))
                              (map #(count (get results %)))
                              (reduce +))
                  :warnings (str/replace errors #"(?m)^Analyzing .*\n?" "")})]
      {:count (->> runs
                   (map :count)
                   (reduce +))
       :warnings (str/join (map :warnings runs))})))

(def ^:private top-level-config-keys
  "Config keys that name no group."
  #{:baseline :experimental-clj :rules :fail-level})

(def ^:private page-groups
  "The groups the labeled examples of a page run under, for a page not named after one group."
  {"rules.md" #{:a11y :forbid-props :reagent :react-testing-library-cljs}})

(defn- other-blocks
  "Return the blocks of a page that are neither a rule's example block nor its Left alone block, with the section's rule."
  [text]
  (for [section (str/split text #"(?m)^#+ ")
        :let [rule (some->> section (re-find #"(?m)^`([^`]+)` ·") second keyword)
              rule-blocks (when rule
                            #{(first (code-blocks section))
                              (some->> (str/split section #"(?m)^\*\*Left alone:\*\*$" 2) second code-blocks first)})]
        block (fenced-blocks section)
        :when (not (contains? rule-blocks block))]
    (assoc block :rule rule)))

(defn- config-block?
  "True when a block is config: an `edn` block, or one map keyed by keywords."
  [{:keys [code lang]}]
  (or (= "edn" lang)
      (let [forms (->> (p/parse-string-all code) n/children (remove n/whitespace-or-comment?))]
        (and (= 1 (count forms))
             (= :map (n/tag (first forms)))
             (every? keyword? (keys (n/sexpr (first forms))))))))

(defn- expectations
  "Pair each example with `:flagged` or `:left-alone`, read from its label or, for a label that names neither, the one before."
  [examples]
  (rest (reductions (fn [[_ previous]
                         {:keys [label]
                          :as example}]
                      [example (cond
                                 (some->> label (re-find #"(?i)^flagged")) :flagged
                                 (some->> label (re-find #"(?i)^(left alone|fix)")) :left-alone
                                 :else previous)])
                    [nil nil]
                    examples)))

(defn- config-problems
  "Return what is wrong with a config: an unknown key, an invalid rule policy, or a group that refuses it.

  The checks cannot see an option a group ignores, such as a misspelled key inside a group's map."
  [config]
  (let [default-groups (assemble-groups {} false)
        config-keys (->> default-groups
                         (map group/group-id)
                         (into top-level-config-keys))
        unknown-keys (->> config
                          keys
                          (remove config-keys))
        group-error (try
                      (assemble-groups config false)
                      (binding [*err* (java.io.StringWriter.)]
                        (severity/policy default-groups config {} false))
                      nil
                      (catch Exception e
                        (ex-message e)))]
    (cond-> []
      (seq unknown-keys) (conj (str "keys that name no group: " (vec unknown-keys)))
      group-error (conj group-error))))

(defn- declared-rules
  "Return every rule a group declares, however it declares it."
  [rule-group]
  (into (set (keys (group/suggestions rule-group)))
        (keys (group/rule->tier rule-group))))

(deftest fence-defaults-to-cljs
  (is (= [{:code ";; flagged\n(+ n 1)\n"
           :file-type "cljs"
           :lang "clojure"}]
         (fenced-blocks "```clojure\n;; flagged\n(+ n 1)\n```"))
      "existing fences keep their file type"))

(deftest fence-reads-clj
  (is (= ["clj"]
         (map :file-type (fenced-blocks "```clojure clj\n(+ n 1)\n```")))
      "clj follows the language word"))

(deftest fence-reads-cljs
  (is (= ["cljs"]
         (map :file-type (fenced-blocks "```clojure cljs\n(+ n 1)\n```")))
      "cljs can be explicit"))

(deftest fence-reads-cljc
  (is (= ["cljc"]
         (map :file-type (fenced-blocks "```clojure cljc\n#?(:cljs [:img])\n```")))
      "cljc follows the language word"))

(deftest config-fence-keeps-its-language
  (let [[block] (fenced-blocks "```edn\n{:idioms {:min-calls 4}}\n```")]
    (is (= "edn" (:lang block)))
    (is (config-block? block))))

(deftest code-blocks-skip-config-fences
  (is (= [{:code "(+ n 1)\n"
           :file-type "clj"
           :lang "clojure"}]
         (code-blocks "```edn\n{:idioms {}}\n```\n\n```clojure clj\n(+ n 1)\n```"))
      "config fences cannot become a rule's first example block"))

(deftest rule-sections-keep-file-types-and-config
  (let [[section] (rule-sections (str "### Step\n\n`plus-minus-one` · cleanup — Step.\n\n"
                                      "```clojure clj\n;; config {:idioms {:min-calls 4}}\n"
                                      ";; flagged\n(+ n 1)\n;; fix\n(inc n)\n```\n\n"
                                      "**Left alone:**\n\n```clojure cljc\n"
                                      ";; config {:idioms {:min-lines 3}}\n;; literal\n(+ 30 1)\n```"))]
    (is (= [{:code "(+ n 1)"
             :file-type "clj"
             :lang "clojure"}] (:flagged section)))
    (is (= [{:code "(inc n)"
             :file-type "clj"
             :lang "clojure"}] (:fix section)))
    (is (= [{:code "(+ 30 1)"
             :file-type "cljc"
             :lang "clojure"}] (:left-alone section)))
    (is (= {:idioms {:min-calls 4
                     :min-lines 3}}
           (:config section)))))

(deftest other-blocks-distinguish-file-types
  (let [code ";; flagged\n(+ n 1)\n;; fix\n(inc n)\n"
        blocks (other-blocks (str "### Step\n\n`plus-minus-one` · cleanup — Step.\n\n"
                                  "```clojure\n" code "```\n\n"
                                  "```clojure clj\n" code "```"))]
    (is (= [{:code code
             :file-type "clj"
             :lang "clojure"
             :rule :plus-minus-one}]
           blocks)
        "same code in a different file type still runs as another block")))

(deftest typed-block-keeps-labels-and-config
  (let [[block] (fenced-blocks (str "```clojure clj\n;; config {:idioms {:min-calls 4}}\n"
                                    ";; flagged\n(+ n 1)\n;; another step\n(- n 1)\n"
                                    ";; fix\n(inc n)\n;; left alone\n(+ 30 1)\n```"))
        {:keys [config examples]} (labeled-examples (:code block))]
    (is (= {:idioms {:min-calls 4}} config))
    (is (= [:flagged :flagged :left-alone :left-alone] (->> examples
                                                            expectations
                                                            (map second))))))

(deftest clj-example-in-ui-group-is-docs-error
  (doseq [rule-group (assemble-groups docs-config true)
          :when (= #{:cljs} (group/platforms rule-group))
          :let [page-name (str (name (group/group-id rule-group)) ".md")
                message (try
                          (findings [rule-group] #{} {:code "[:img]"
                                                      :file-type "clj"
                                                      :page-name page-name})
                          nil
                          (catch clojure.lang.ExceptionInfo e
                            (ex-message e)))]]
    (is (= (str page-name ": .clj example has no group that reads .clj:\n[:img]") message)
        "even a left-alone example fails when its group cannot read .clj")))

(deftest clj-example-runs-with-clj-reading
  (let [groups (filter #(= :idioms (group/group-id %)) (assemble-groups docs-config true))
        run-group temp-project/run-group
        observed (atom nil)
        result (with-redefs [temp-project/run-group
                             (fn [rule-group files]
                               (let [result (run-group rule-group files)]
                                 (reset! observed {:extensions (group/file-extensions rule-group)
                                                   :files files
                                                   :result result})
                                 result))]
                 (findings groups #{:plus-minus-one} {:code "(map #(+ % 1) counts)"
                                                      :file-type "clj"
                                                      :page-name "idioms.md"}))]
    (is (= {:count 1
            :warnings ""}
           result))
    (is (contains? (:extensions @observed) ".clj")
        "experimental mode enables .clj reading on the group")
    (is (= ["core.clj"] (keys (:files @observed))))
    (is (= ["Write #(inc %)"] (map :hint (get-in @observed [:result :results :plus-minus-one])))
        "Clojure keeps the function literal where ClojureScript recommends bare inc")))

(deftest clj-example-skips-groups-that-do-not-read-clj
  (let [groups (filter #(contains? #{:a11y :idioms} (group/group-id %)) (assemble-groups docs-config true))
        run-group temp-project/run-group
        observed (atom [])]
    (with-redefs [temp-project/run-group (fn [rule-group files]
                                           (swap! observed conj (group/group-id rule-group))
                                           (run-group rule-group files))]
      (is (= {:count 1
              :warnings ""}
             (findings groups #{:plus-minus-one :img-alt-missing}
                       {:code "(defn next-page [n] (+ n 1))\n[:img]"
                        :file-type "clj"
                        :page-name "mixed.md"}))))
    (is (= [:idioms] @observed))))

(deftest cljc-example-writes-cljc-file
  (let [groups (filter #(= :a11y (group/group-id %)) (assemble-groups docs-config true))
        run-group temp-project/run-group
        observed (atom nil)
        result (with-redefs [temp-project/run-group (fn [rule-group files]
                                                      (reset! observed files)
                                                      (run-group rule-group files))]
                 (findings groups #{:img-alt-missing} {:code "(defn logo [] #?(:clj [:img] :cljs [:img]))"
                                                       :file-type "cljc"
                                                       :page-name "a11y.md"}))]
    (is (= ["core.cljc"] (keys @observed)))
    (is (= {:count 1
            :warnings ""}
           result)
        "only the ClojureScript branch contributes a finding")))

(deftest cljc-example-ignores-clj-branch
  (let [groups (filter #(= :a11y (group/group-id %)) (assemble-groups docs-config true))]
    (is (= {:count 0
            :warnings ""}
           (findings groups #{:img-alt-missing} {:code "(defn logo [] #?(:clj [:img] :cljs [:img {:alt \"\"}]))"
                                                 :file-type "cljc"
                                                 :page-name "a11y.md"})))))

(deftest cljc-test-example-writes-test-file
  (let [groups (filter #(= :tests (group/group-id %)) (assemble-groups docs-config true))
        run-group temp-project/run-group
        observed (atom nil)
        result (with-redefs [temp-project/run-group (fn [rule-group files]
                                                      (reset! observed files)
                                                      (run-group rule-group files))]
                 (findings groups #{:assertion-message-inline}
                           {:code "(deftest works (is (= 1 1) \"inline\"))"
                            :file-type "cljc"
                            :page-name "tests.md"}))]
    (is (= ["core_test.cljc"] (keys @observed)))
    (is (str/starts-with? (get @observed "core_test.cljc") "(ns example.core-test ")
        "test examples keep their test namespace")
    (is (= {:count 1
            :warnings ""}
           result))))

(deftest chunks-split-examples-at-comments
  (is (= ["(def a 1)" "(def b 2)"]
         (chunks "(def a 1)\n\n(def b 2)"))
      "a blank line ends an example that opens with no comment")
  (is (= ["(def a 1)\n\n(def b a)" "(def c 3)"]
         (chunks ";; a and b\n(def a 1)\n\n(def b a)\n;; c\n(def c 3)"))
      "commented example runs past a blank line to the next comment")
  (is (= ["(def a 1)" "(def b 2)"]
         (chunks "(def a 1)\n;; b\n(def b 2)"))
      "comment right after a form starts a new example")
  (is (= ["(def a 1) ;; note\n(def b a)"]
         (chunks "(def a 1) ;; note\n(def b a)"))
      "comment after code on the same line starts nothing"))

(deftest merge-configs-merges-at-every-depth
  (is (= {:a11y {:component-aliases {'a/x :button
                                     'b/y :dialog}}}
         (merge-configs {:a11y {:component-aliases {'a/x :button}}} {:a11y {:component-aliases {'b/y :dialog}}}))
      "maps merge below the group map")
  (is (= {:forbid-props [{:prop :aria-disabled} {:prop :style}]}
         (merge-configs {:forbid-props [{:prop :aria-disabled}]} {:forbid-props [{:prop :style}]}))
      "vectors join")
  (is (= {:idioms {:min-calls 4}}
         (merge-configs {:idioms {:min-calls 3}} {:idioms {:min-calls 4}}))
      "later value wins"))

(deftest unrelated-parts-find-an-unlabeled-example
  (is (= ["(def b 2)"]
         (unrelated-parts "(def a 1)\n\n(def b 2)"))
      "part that uses nothing defined above is another example")
  (is (empty? (unrelated-parts "(defn- face [] [:span \"x\"])\n\n(defn button [] [:button [face]])"))
      "part that uses a name defined above belongs to the example"))

(defn- check-rule-sections [page-name text rule-group]
  (let [group-id (group/group-id rule-group)
        sections (rule-sections text)]
    (testing page-name
      (is (= (declared-rules rule-group) (->> sections
                                              (map :rule)
                                              set))
          "every rule the group declares has a section with its key line, and no section names another")
      (doseq [{:keys [config rule flagged fix left-alone links opt-in?]} sections
              :let [problems (config-problems config)
                    rule-group (if (and config (empty? problems))
                                 (->> (assemble-groups (merge-configs docs-config config) true)
                                      (filter #(= group-id (group/group-id %)))
                                      first)
                                 rule-group)]]
        (testing (name rule)
          (is (empty? problems)
              (str "config line fails the config checks: " problems))
          (is (seq flagged)
              "every rule shows code it flags")
          (is (= (= :off (get (group/default-levels rule-group) rule)) opt-in?)
              "an opt-in rule's section says why right under its key line, and no other section has the note")
          (doseq [anchor links]
            (is (contains? (anchors text) anchor)
                (str "key-line link points at no heading: #" anchor)))
          (doseq [{:keys [code]} (concat flagged fix left-alone)]
            (is (empty? (unrelated-parts code))
                (str "example spans a blank line, but a part uses nothing defined above it; "
                     "give that part its own comment:\n" code)))
          (doseq [{:keys [code]
                   :as example} flagged
                  :let [{:keys [count warnings]} (findings [rule-group] #{rule}
                                                           (assoc example :page-name page-name :config config))]]
            (is (str/blank? warnings)
                (str "flagged example does not parse:\n" code "\n" warnings))
            (is (pos? count)
                (str "flagged example is not flagged:\n" code)))
          (doseq [{:keys [code]
                   :as example} (concat fix left-alone)
                  :let [{:keys [count warnings]} (findings [rule-group] #{rule}
                                                           (assoc example :page-name page-name :config config))]]
            (is (str/blank? warnings)
                (str "fix or left-alone example does not parse:\n" code "\n" warnings))
            (is (zero? count)
                (str "fix or left-alone example is flagged:\n" code))))))))

(defn- check-rule-page [page-name text rule-group]
  (testing page-name
    (is (some? rule-group)
        "every page is named after a group"))
  (when rule-group
    (check-rule-sections page-name text rule-group)))

(deftest misnamed-rule-page-reports-missing-group
  (let [reports (atom [])]
    (binding [clojure.test/report #(swap! reports conj (assoc % :contexts clojure.test/*testing-contexts*))]
      (check-rule-page "a11yy.md" (slurp "docs/rules/a11y.md") nil))
    (is (= [{:type :fail
             :message "every page is named after a group"
             :contexts '("a11yy.md")}]
           (mapv #(select-keys % [:type :message :contexts]) @reports))
        "misnamed page reports its name and skips group checks")))

(deftest rule-examples-match-the-tool
  (let [groups (into {} (map (juxt group/group-id identity)) (assemble-groups docs-config true))
        pages (->> (io/file "docs/rules") .listFiles (filter #(str/ends-with? (.getName ^File %) ".md")))]
    (is (seq pages))
    (doseq [^File page pages
            :let [group-id (-> page .getName (str/replace #"\.md$" "") keyword)]]
      (check-rule-page (.getName page) (slurp page) (get groups group-id)))))

(def ^:private wrong-result-messages
  "The message for an example that does not give the result its label expects."
  {:flagged "flagged example is not flagged"
   :left-alone "left-alone example is flagged"})

(defn- other-page-blocks
  "Return the other blocks of every docs page, each with its page name and the groups its examples run under."
  []
  (for [^File page (->> (io/file "docs/rules")
                        .listFiles
                        (filter #(str/ends-with? (.getName ^File %) ".md"))
                        (concat [(io/file "docs/rules.md") (io/file "README.md")
                                 (io/file "docs/severity.md") (io/file "docs/baseline.md")]))
        :let [page-name (.getName page)]
        block (other-blocks (slurp page))]
    (assoc block
           :page-group-ids (get page-groups page-name #{(keyword (str/replace page-name #"\.md$" ""))})
           :page-name page-name)))

(deftest config-blocks-pass-the-config-checks
  (doseq [{:keys [code page-name]} (filter config-block? (other-page-blocks))
          :let [problems (config-problems (edn/read-string code))]]
    (is (empty? problems)
        (str page-name ": config block fails the config checks: " problems "\n" code))))

(deftest labeled-blocks-match-the-tool
  (doseq [{:keys [code file-type page-group-ids page-name rule]} (remove config-block? (other-page-blocks))
          :let [{:keys [config examples]} (labeled-examples code)
                problems (config-problems config)
                groups (filter #(contains? page-group-ids (group/group-id %))
                               (assemble-groups (if (empty? problems) (merge-configs docs-config config) docs-config) true))]]
    (testing (str page-name " " (some-> rule name))
      (is (seq examples)
          (str "code block holds no example:\n" code))
      (is (seq groups)
          (str "no group runs the examples of " page-name "; add the page to page-groups"))
      (is (empty? problems)
          (str "config line fails the config checks: " problems "\n" code))
      (doseq [[{:keys [code]} expectation] (expectations examples)
              :let [rules (if rule #{rule} (into #{} (mapcat declared-rules) groups))
                    {finding-count :count
                     :keys [warnings]} (findings groups rules {:code code
                                                               :file-type file-type
                                                               :page-name page-name
                                                               :config config})]]
        (is (some? expectation)
            (str "example has no label that starts with flagged or left alone:\n" code))
        (is (empty? (unrelated-parts code))
            (str "example spans a blank line, but a part uses nothing defined above it:\n" code))
        (is (str/blank? warnings)
            (str "example does not parse:\n" code "\n" warnings))
        (is (= (= :flagged expectation) (pos? finding-count))
            (str (wrong-result-messages expectation) ":\n" code))))))

(def ^:private suggestion-limit
  "Characters a suggestion may spend: a sentence or two naming the fix, the docs carrying the rest."
  280)

(deftest suggestions-are-short-and-anchor-their-docs
  (doseq [rule-group (assemble-groups {} false)
          :let [page (name (group/group-id rule-group))
                text (slurp (io/file "docs/rules" (str page ".md")))
                rule->anchor (->> (rule-sections text) (map (juxt :rule :anchor)) (into {}))
                anchors (group/docs-anchors rule-group)]]
    (testing page
      (is (= (set (keys (group/suggestions rule-group))) (set (keys anchors)))
          "every rule with a suggestion has a docs anchor, and no other rule does")
      (doseq [[rule suggestion] (group/suggestions rule-group)]
        (testing (name rule)
          (is (<= (count suggestion) suggestion-limit)
              (str "suggestion runs past " suggestion-limit " characters: " (count suggestion)))
          (is (= (rule->anchor rule) (get anchors rule))
              (str "anchor #" (get anchors rule) " is not rule's section #" (rule->anchor rule))))))))

(deftest docs-headings-have-distinct-anchors
  (doseq [^File page (.listFiles (io/file "docs/rules"))
          :when (str/ends-with? (.getName page) ".md")
          :let [headings (map second (re-seq #"(?m)^#+ (.*)$" (slurp page)))
                duplicates (->> headings (map heading-anchor) frequencies (filter #(< 1 (val %))) (map key))]]
    (is (empty? duplicates)
        (str (.getName page) ": headings share anchors GitHub would suffix, so a link misses: " (vec duplicates)))))

(deftest confirmation-documentation-examples
  (is (empty? (config-problems {:rules {:idioms/* :off
                                        :cond-else-nil :error}
                                :fail-level :warning}))
      "documentation harness validates rule maps and thresholds")
  (doseq [config [{:rules {:missing :error}}
                  {:fail-level :off}
                  {:rules {}
                   :fail-on []}]]
    (is (seq (config-problems config))
        "documentation harness rejects invalid level configuration")))

(deftest docs-example-applies-configured-off-rule
  (let [text (str/replace-first (slurp "docs/rules/a11y.md")
                                "```clojure\n;; flagged\n(defn logo"
                                "```clojure\n;; config {:rules {:a11y/img-alt-missing :off}}\n;; flagged\n(defn logo")
        rule-group (->> (assemble-groups docs-config true)
                        (filter #(= :a11y (group/group-id %)))
                        first)
        reports (atom [])]
    (binding [clojure.test/report #(swap! reports conj %)]
      (check-rule-page "a11y.md" text rule-group))
    (is (= ["flagged example is not flagged:"]
           (->> @reports
                (filter #(= :fail (:type %)))
                (mapv #(-> % :message str/split-lines first))))
        "real page checking path rejects disabled flagged example")
    (is (not-any? #(= :error (:type %)) @reports)
        "fixture runs without checker errors")))
