(ns cljs-patrol.reporters.html
  "Generates a self-contained HTML report from cljs-patrol analysis results."
  (:require
   [cljs-patrol.baseline :as baseline]
   [cljs-patrol.fs :as fs]
   [cljs-patrol.group :as group]
   [cljs-patrol.severity :as severity]
   [clojure.java.io :as io]
   [clojure.string :as str]
   [hiccup.page :refer [html5]]
   [hiccup.util :refer [raw-string]])
  (:import
   (java.nio.file
    Path)))

(def ^:private css #_{:clj-kondo/ignore [:discouraged-var]} (slurp (io/resource "cljs_patrol/report.css")))

(def ^:private js
  (str
   "document.querySelectorAll('th[data-sort]').forEach(function(th){"
   "th.addEventListener('click',function(){"
   "var table=th.closest('table');"
   "var tbody=table.querySelector('tbody');"
   "var col=Array.from(th.parentElement.children).indexOf(th);"
   "var asc=th.getAttribute('data-asc')!=='1';"
   "th.setAttribute('data-asc',asc?'1':'0');"
   "table.querySelectorAll('th').forEach(function(t){"
   "t.textContent=t.textContent.replace(/ [\\u25b2\\u25bc]$/,'');});"
   "th.textContent=th.textContent+(asc?' \\u25b2':' \\u25bc');"
   "var rows=Array.from(tbody.querySelectorAll('tr'));"
   "rows.sort(function(a,b){"
   "var av=a.children[col]?a.children[col].textContent.trim():'';"
   "var bv=b.children[col]?b.children[col].textContent.trim():'';"
   "var an=parseFloat(av),bn=parseFloat(bv);"
   "if(!isNaN(an)&&!isNaN(bn))return asc?an-bn:bn-an;"
   "return asc?av.localeCompare(bv):bv.localeCompare(av);});"
   "rows.forEach(function(r){tbody.appendChild(r);});});});"
   "document.querySelectorAll('[data-action]').forEach(function(b){"
   "b.addEventListener('click',function(){"
   "var open=b.getAttribute('data-action')==='expand-all';"
   "document.querySelectorAll('details').forEach(function(d){d.open=open;});});});"))

(defn- vscode-link [file-system file row]
  (format "vscode://file/%s:%d" (fs/absolute-text file-system file) row))

(defn- cell-value [file-system col item]
  (case col
    :keyword (str (:kw item))
    :file [:a {:href (vscode-link file-system (:file item) (:row item))} (:file item)]
    :line (str (:row item))
    :form (-> item :form str str/trim)
    :hint (str (:hint item))))

(defn- col-header [col]
  (case col
    :keyword "Keyword"
    :file "File"
    :line "Line"
    :form "Form"
    :hint "Fix"))

(def ^:private url-pattern #"https?://\S+")

(defn- linkify
  "Return a seq of hiccup children for `s`, with any http(s) URL made an anchor.

  The URL is preserved as its own link text. The result is a Clojure sequence
  rather than a vector, so hiccup inlines it as siblings."
  [s]
  (when s
    (let [parts (str/split s url-pattern -1)
          urls (re-seq url-pattern s)]
      (loop [ps parts, us urls, acc []]
        (cond
          (empty? ps) (seq acc)
          (empty? us) (seq (conj acc (first ps)))
          :else (recur (rest ps) (rest us)
                       (conj acc (first ps)
                             [:a {:href (first us)
                                  :target "_blank"
                                  :rel "noopener"}
                              (first us)])))))))

(defn- render-summary [{:keys [title cnt blocking? description]}]
  [:summary
   [:span.title title " (" cnt ")"
    (when blocking? [:span.blocking-badge "BLOCKING"])]
   (when (seq description)
     [:span.desc (linkify description)])])

(defn- render-details [file-system {:keys [title description columns items rule-key]} policy]
  (let [cnt (count items)
        blocking? (and (pos? cnt) (severity/blocking? policy rule-key))]
    [:details (if (pos? cnt) {:open true} {})
     (render-summary {:title title
                      :cnt cnt
                      :blocking? blocking?
                      :description description})
     [:table.issues
      [:thead
       [:tr (map #(vector :th {:data-sort ""} (col-header %)) columns)]]
      [:tbody
       (map (fn [item]
              [:tr (map #(vector :td (cell-value file-system % item)) columns)])
            items)]]]))

(defn- key->title [k]
  (-> (name k)
      (str/replace #"-" " ")
      str/capitalize))

(defn- infer-columns
  "Columns for a section, chosen from the first item's shape.
  The Fix column is added only when some item carries a `:hint`, so groups that
  attach none keep the narrower table."
  [items]
  (let [base (if (contains? (first items) :form)
               [:form :file :line]
               [:keyword :file :line])]
    (cond-> base
      (some :hint items) (conj :hint))))

(defn- aggregate-sections [g g-idx run-results]
  (let [guides (group/guides g)
        first-result (-> run-results first :group-results (nth g-idx))
        display-keys (keep (fn [[k v]] (when (sequential? v) k)) first-result)]
    (mapv (fn [k]
            (let [all-items (->> run-results
                                 (mapcat (fn [{:keys [source-dir group-results]}]
                                           (map #(with-meta % (assoc (meta %) ::source-dir (fs/absolute source-dir)))
                                                (get (nth group-results g-idx) k))))
                                 vec)]
              {:title (key->title k)
               :description (let [{:keys [text docs]} (get guides k)]
                              (str text (when docs (str " Docs: " docs))))
               :columns (infer-columns all-items)
               :items all-items
               :rule-key k}))
          display-keys)))

(defn- aggregate-summary [g g-idx run-results]
  (let [per-dir-lines (mapv (fn [rr]
                              (group/summary-lines g (nth (:group-results rr) g-idx)))
                            run-results)
        first-lines (first per-dir-lines)
        n (count first-lines)]
    (->> n
         range
         (mapv (fn [i]
                 (let [label (first (nth first-lines i))
                       total (->> per-dir-lines
                                  (map #(second (nth % i)))
                                  (reduce +))]
                   [label total]))))))

(defn- render-summary-table [enabled-groups run-results]
  (let [all-rows (mapcat (fn [g g-idx]
                           (aggregate-summary g g-idx run-results))
                         enabled-groups
                         (range))]
    [:table.summary
     [:thead [:tr [:th "Check"] [:th "Count"]]]
     [:tbody
      (map (fn [[label cnt]]
             [:tr {:class (if (zero? cnt) "ok" "warn")}
              [:td (str label)]
              [:td cnt]])
           all-rows)]]))

(def ^:private details-toolbar
  [:div.details-toolbar
   [:button {:type "button"
             :data-action "expand-all"} "Expand all"]
   [:button {:type "button"
             :data-action "collapse-all"} "Collapse all"]])

(defn- render-group-section [file-system g g-idx run-results policy]
  [:section
   [:h2 (group/group-name g)]
   (map #(render-details file-system % policy)
        (aggregate-sections g g-idx run-results))])

(defn- render-html [file-system enabled-groups run-results policy]
  (let [dirs (->> run-results
                  (map :source-text)
                  (str/join ", "))
        timestamp (str (java.time.LocalDateTime/now))]
    (html5 {:lang "en"}
           [:head
            [:meta {:charset "UTF-8"}]
            [:title "cljs-patrol report"]
            [:style (raw-string css)]]
           [:body
            [:h1 "cljs-patrol report"]
            [:p "Generated: " timestamp " | Analyzed: " dirs]
            [:h2 "Summary"]
            (render-summary-table enabled-groups run-results)
            details-toolbar
            (map-indexed (fn [i g] (render-group-section file-system g i run-results policy))
                         enabled-groups)
            [:script (raw-string js)]])))

(defn- write-html [^Path output-path html]
  (with-open [w (fs/text-writer output-path)]
    (.write w (str html))))

(defn write-report
  ([enabled-groups run-results output-path]
   (write-report enabled-groups run-results output-path (severity/policy enabled-groups {} {} false)))
  ([enabled-groups run-results ^Path output-path policy]
   (write-html output-path (render-html (fs/file-system-of output-path) enabled-groups run-results policy))))

(defn- render-baseline-details [file-system {:keys [title description columns items rule-key]} new-identities
                                policy]
  (let [cnt (count items)
        blocking? (and (severity/blocking? policy rule-key)
                       (some #(contains? new-identities (baseline/issue->identity rule-key % (::source-dir (meta %)))) items))]
    [:details (if (pos? cnt) {:open true} {})
     (render-summary {:title title
                      :cnt cnt
                      :blocking? blocking?
                      :description description})
     [:table.issues
      [:thead
       [:tr (map #(vector :th {:data-sort ""} (col-header %)) columns)]]
      [:tbody
       (map (fn [item]
              (let [id (baseline/issue->identity rule-key item (::source-dir (meta item)))
                    row-class (if (contains? new-identities id)
                                "new-issue" "baseline-issue")]
                [:tr {:class row-class}
                 (map #(vector :td (cell-value file-system % item)) columns)]))
            items)]]]))

(defn- render-baseline-html
  [file-system enabled-groups run-results new-identities fixed-count policy
   blocking-count warning-count]
  (let [dirs (->> run-results
                  (map :source-text)
                  (str/join ", "))
        timestamp (str (java.time.LocalDateTime/now))]
    (html5 {:lang "en"}
           [:head
            [:meta {:charset "UTF-8"}]
            [:title "cljs-patrol report (baseline)"]
            [:style (raw-string css)]]
           [:body
            [:h1 "cljs-patrol report (baseline)"]
            [:p "Generated: " timestamp " | Analyzed: " dirs]
            (when (seq policy)
              [:div.tier-summary
               (str "New: " blocking-count " blocking, " warning-count " warnings.")])
            (when (pos? fixed-count)
              [:div.baseline-banner
               (str fixed-count " baseline issues no longer present - consider running --baseline-write to refresh.")])
            [:h2 "Summary"]
            (render-summary-table enabled-groups run-results)
            details-toolbar
            (map-indexed
             (fn [i g]
               [:section
                [:h2 (group/group-name g)]
                (map #(render-baseline-details file-system % new-identities policy)
                     (aggregate-sections g i run-results))])
             enabled-groups)
            [:script (raw-string js)]])))

(defn write-baseline-report
  ([enabled-groups run-results output-path new-identities fixed-count]
   (write-baseline-report enabled-groups run-results output-path
                          new-identities fixed-count (severity/policy enabled-groups {} {} true)))
  ([enabled-groups run-results ^Path output-path new-identities fixed-count policy]
   (let [new-rows (for [{:keys [source-dir group-results]} run-results
                        result group-results
                        [rule items] result
                        :when (sequential? items)
                        item items
                        :when (contains? new-identities (baseline/issue->identity rule item (fs/absolute source-dir)))]
                    rule)
         blocking-count (->> new-rows
                             (filter #(severity/blocking? policy %))
                             count)
         warning-count (- (count new-rows) blocking-count)]
     (write-html output-path
                 (render-baseline-html (fs/file-system-of output-path) enabled-groups run-results new-identities fixed-count
                                       policy blocking-count warning-count)))))
