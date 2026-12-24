(ns cljs-patrol.reporters.console
  "Console output laid out like ESLint's stylish format.
  Findings are grouped by file, one line each, then come the totals and the docs of the rules that fired."
  (:require
   [clojure.string :as str]))

(def ^:private subject-width 60)

(defn- subject [{:keys [kw form]}]
  (let [text (if form
               (str/replace (str/trim form) #"\s+" " ")
               (str kw))]
    (if (> (count text) subject-width)
      (str (subs text 0 (dec subject-width)) "\u2026")
      text)))

(defn finding
  "Shape one rule's finding as a console row."
  [rule-key severity {:keys [hint]
                      :as item}]
  {:col (:col item)
   :file (str (:file item))
   :message (if hint (str (subject item) ": " hint) (subject item))
   :row (:row item)
   :rule rule-key
   :severity severity})

(defn- position [{:keys [row col]}]
  (if col (str row ":" col) (str row)))

(defn- widest [f rows]
  (apply max 1 (map (comp count f) rows)))

(defn- pad-right [text width]
  (format (str "%-" width "s") text))

(defn- file-lines [file findings]
  (let [rows (sort-by (juxt :row #(or (:col %) 0)) findings)
        position-width (widest position rows)
        severity-width (widest :severity rows)
        message-width (widest :message rows)]
    (->> rows
         (map (fn [row]
                (str "  " (format (str "%" position-width "s") (position row))
                     "  " (pad-right (:severity row) severity-width)
                     "  " (pad-right (:message row) message-width)
                     "  " (name (:rule row)))))
         (cons file))))

(defn- counted [n word]
  (str n " " word (when (not= 1 n) "s")))

(defn- totals-line [findings {:keys [present fixed strict?]
                              :as baseline} unreadable]
  (let [by-severity (->> findings
                         (map :severity)
                         frequencies)
        problems (- (count findings) (get by-severity "baseline" 0))
        baseline-part (when baseline
                        (str " \u00b7 " present " in baseline, " fixed " fixed"))]
    (cond
      (pos? problems) (str "\u2716 " (counted problems "problem")
                           " (" (counted (get by-severity "error" 0) "error")
                           ", " (counted (get by-severity "warning" 0) "warning")
                           (when-let [info (get by-severity "info")]
                             (str ", " info " info"))
                           ")" baseline-part)
      (and strict? (pos? fixed)) (str "\u2716 No new problems" baseline-part)
      (pos? unreadable) (str "\u2716 " (counted unreadable "file") " could not be parsed" baseline-part)
      :else (str "\u2714 No " (when baseline "new ") "problems" baseline-part))))

(defn- fixed-line [{:keys [fixed strict?]}]
  (when (pos? (or fixed 0))
    (str (counted fixed "baseline issue") " no longer present. "
         (if strict?
           "--strict-baseline fails the run until --baseline-write refreshes the baseline."
           "Run --baseline-write to refresh the baseline."))))

(defn- docs-lines [findings docs]
  (let [fired (->> findings (map :rule) distinct (filter #(get docs %)) (sort-by name))]
    (when (seq fired)
      (let [rule-width (widest name fired)]
        (->> fired
             (map #(str "  " (pad-right (name %) rule-width) "  " (docs %)))
             (cons "Rule docs:"))))))

(defn print-report
  "Print `findings` grouped by file, then the totals and a docs link per rule that fired.
  Options:
    :docs - rule-key -> docs URL
    :baseline - {:present n :fixed n :strict? bool}, for a run compared against a baseline
    :unreadable - how many files could not be parsed"
  [findings {:keys [docs baseline unreadable]}]
  (doseq [[file file-findings] (->> findings
                                    (group-by :file)
                                    (sort-by key))]
    (println)
    (run! println (file-lines file file-findings)))
  (println)
  (println (totals-line findings baseline (or unreadable 0)))
  (some-> (fixed-line baseline) println)
  (when-let [lines (docs-lines findings docs)]
    (println)
    (run! println lines)))
