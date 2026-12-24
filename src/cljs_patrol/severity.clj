(ns cljs-patrol.severity
  "Resolve rule levels and blocking thresholds."
  (:require
   [cljs-patrol.group :as group]
   [clojure.string :as str]))

(def tiers #{:bugs :deprecations :cleanup})

(defn collect-rule->tier [groups]
  (->> groups
       (mapcat group/rule->tier)
       (into {})))

(defn annotate-tiers
  "Attach :tier to each issue in a group result map, based on the group's rule->tier.
  Issues for info-only rules (absent from the map) get :tier nil."
  [group result]
  (let [tier-map (group/rule->tier group)]
    (->> result
         (map (fn [[rule-key v]]
                [rule-key (if (sequential? v)
                            (mapv #(assoc % :tier (get tier-map rule-key)) v)
                            v)]))
         (into {}))))

(def levels #{:off :info :warning :error})
(def fail-levels #{:info :warning :error})

(defn rule-catalog [groups]
  (into {}
        (mapcat (fn [g]
                  (when (= :tier (group/group-id g))
                    (throw (ex-info "Group id :tier is reserved." {})))
                  (for [rule (keys (group/suggestions g))]
                    [(keyword (name (group/group-id g)) (name rule))
                     {:rule rule
                      :group (group/group-id g)
                      :tier (get (group/rule->tier g) rule)
                      :default (get (group/default-levels g) rule)
                      :experimental? (group/experimental? g rule)}])))
        groups))

(defn- valid-values [values cli?]
  (->> values (map (if cli? name str)) sort (str/join ", ")))

(defn- invalid!
  ([kind value valid] (invalid! kind value valid false))
  ([kind value valid cli?]
   (throw (ex-info (str "Unknown " kind ": " (if cli? (name value) (pr-str value))
                        ". Valid values: " (valid-values valid cli?)) {}))))

(defn resolve-rules [catalog rules]
  (let [group-keys (into #{} (map #(keyword (name (:group %)) "*")) (vals catalog))
        tier-keys (into #{} (map #(keyword "tier" (name %))) tiers)
        qualified (into (set (keys catalog)) (concat group-keys tier-keys))
        bare (into {} (map (fn [[k data]] [(:rule data) k])) catalog)
        valid (into qualified (keys bare))]
    (when-not (map? rules)
      (invalid! ":rules map" rules valid))
    (reduce-kv
     (fn [resolved k level]
       (let [canonical (cond
                         (contains? qualified k) k
                         (contains? bare k) (get bare k)
                         :else (invalid! "rule key" k valid))]
         (when-not (contains? levels level)
           (invalid! "rule level" level levels))
         (when (contains? resolved canonical)
           (invalid! "duplicate rule key" k valid))
         (assoc resolved canonical level)))
     {} rules)))

(defn- selected-level
  "Pick the most specific level set for rule `k`. Only the rule's own key turns on an experimental rule."
  [rules k {:keys [group tier default experimental?]}]
  (if experimental?
    (get rules k default)
    (get rules k
         (get rules (keyword (name group) "*")
              (get rules (when tier (keyword "tier" (name tier))) default)))))

(defn removed-setting! [setting replacement]
  (throw (ex-info (str setting " was removed in 0.0.70; use " replacement
                       " instead. See docs/severity.md#changed-in-0070.") {})))

(defn policy
  "Resolve both maps before merging, then apply specificity across the merged keys."
  [groups config options baseline?]
  (let [catalog (rule-catalog groups)]
    (doseq [[setting replacement] [[:fail-on ":rules and :fail-level"] [:disabled-rules ":rules"]]
            :when (contains? config setting)]
      (removed-setting! setting replacement))
    (doseq [[settings cli?] [[config false] [options true]]
            :when (contains? settings :fail-level)]
      (when-not (contains? fail-levels (:fail-level settings))
        (invalid! "fail level" (:fail-level settings) fail-levels cli?)))
    (let [rules (merge (resolve-rules catalog (get config :rules {}))
                       (resolve-rules catalog (get options :rules {})))
          current (into {} (for [[k data] catalog] [(:rule data) (selected-level rules k data)]))]
      {:levels current
       :rules rules
       :fail-level (get options :fail-level (get config :fail-level (if baseline? :info :error)))})))

(def ^:private level-rank {:off -1
                           :info 0
                           :warning 1
                           :error 2})

(defn blocking? [policy rule]
  (>= (get level-rank (get (:levels policy) rule :off))
      (get level-rank (:fail-level policy))))

(defn label [policy rule]
  (if (blocking? policy rule) "error" (-> policy :levels (get rule) name)))

(defn off-rules [policy]
  (into #{} (keep (fn [[rule level]] (when (= :off level) rule))) (:levels policy)))

(defn count-by-level [results policy]
  (reduce
   (fn [acc result]
     (reduce-kv
      (fn [acc rule items]
        (if (sequential? items)
          (update acc (if (blocking? policy rule) :blocking :warning) + (count items))
          acc))
      acc result))
   {:blocking 0
    :warning 0}
   results))

(def ^:private tier-order
  "Display order for tiers in list-rules output."
  [:bugs :deprecations :cleanup :info-only])

(defn list-rules
  "Return a map of tier -> sorted seq of {:rule :group :platforms :suggestion :docs :disabled? :experimental?} entries.
  Rules absent from a group's rule->tier go under :info-only."
  ([groups] (list-rules groups (policy groups {} {} false)))
  ([groups policy]
   (let [entries (for [g groups
                       :let [gid (group/group-id g)
                             tier-map (group/rule->tier g)
                             suggs (group/suggestions g)]
                       [rule suggestion] suggs]
                   {:rule rule
                    :key (keyword (name gid) (name rule))
                    :default-level (get (group/default-levels g) rule)
                    :level (get (:levels policy) rule)
                    :disabled? (contains? (off-rules policy) rule)
                    :experimental? (group/experimental? g rule)
                    :group gid
                    :platforms (group/platforms-for-rule g rule)
                    :tier (get tier-map rule :info-only)
                    :suggestion suggestion
                    :docs (group/docs-url g rule)})]
     (->> entries
          (group-by :tier)
          (map (fn [[tier es]]
                 [tier (sort-by (juxt :group :rule) es)]))
          (into {})))))

(defn- truncate [s n]
  (if (<= (count s) n) s (str (subs s 0 n) "...")))

(defn format-rules [tiered]
  (str/join
   "\n"
   (for [tier tier-order
         :let [entries (get tiered tier)]
         :when (seq entries)
         line (concat [(str "\n" (if (= tier :info-only)
                                   "no tier:"
                                   (str (name tier) ":")))]
                      (for [{:keys [rule key group platforms suggestion docs disabled? experimental? default-level level]} entries]
                        (cond-> (format "  %-25s (%s)  [%-9s]  %s"
                                        (str rule)
                                        (name group)
                                        (->> platforms (map name) sort (str/join ", "))
                                        (truncate suggestion 80))
                          key (str " [" key " default " default-level " current " level "]")
                          experimental? (str " [experimental]")
                          disabled? (str " [disabled]")
                          docs (str "\n      " docs))))]
     line)))
