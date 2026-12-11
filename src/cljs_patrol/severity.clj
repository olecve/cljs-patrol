(ns cljs-patrol.severity
  "Resolve rule levels and blocking thresholds, including deprecated settings."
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

(defn tier->rules [rule->tier tier]
  (->> rule->tier
       (filter (fn [[_ t]] (= t tier)))
       (map key)
       set))

(defn- ->tokens
  "Normalize the --fail-on input to a seq of string tokens.
  Accepts a comma-separated string, a sequential of keywords/strings, or nil."
  [input]
  (cond
    (nil? input) []
    (sequential? input) (->> input
                             (map name)
                             (remove str/blank?))
    (string? input) (->> (str/split input #",")
                         (map str/trim)
                         (remove str/blank?))
    :else
    (throw (ex-info "Unsupported --fail-on input"
                    {:input input}))))

(defn parse-fail-on
  "Parse --fail-on input into a set of rule keys.

  Accepts tier names (bugs/deprecations/cleanup), individual rule keywords,
  or the meta value 'all'. Input may be a comma-separated string or a vector
  of keywords/strings. Validates against the given rule->tier map.
  Returns {:ok rules} on success, {:error msg} on unknown tokens."
  [input rule->tier]
  (let [tokens (->tokens input)]
    (if (empty? tokens)
      {:ok #{}}
      (let [all-rules (set (keys rule->tier))
            {:keys [rules unknown]}
            (reduce
             (fn [acc token]
               (cond
                 (= token "all")
                 (update acc :rules into all-rules)

                 (contains? tiers (keyword token))
                 (update acc :rules into (tier->rules rule->tier (keyword token)))

                 (contains? all-rules (keyword token))
                 (update acc :rules conj (keyword token))

                 :else
                 (update acc :unknown conj token)))
             {:rules #{}
              :unknown []}
             tokens)]
        (if (seq unknown)
          {:error (str "Unknown --fail-on tokens: " (str/join ", " unknown))}
          {:ok rules})))))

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
                      :default (get (group/default-levels g) rule)}])))
        groups))

(defn- valid-values [values cli?]
  (->> values (map (if cli? name str)) sort (str/join ", ")))

(defn- invalid!
  ([kind value valid] (invalid! kind value valid false))
  ([kind value valid cli?]
   (throw (ex-info (str "Unknown " kind ": " (pr-str value) ". Valid values: " (valid-values valid cli?)) {}))))

(defn rule-key [g rule]
  (keyword (name (group/group-id g)) (name rule)))

(defn resolve-rules [catalog rules]
  (let [group-keys (into #{} (map #(keyword (name (:group %)) "*")) (vals catalog))
        tier-keys (into #{} (map #(keyword "tier" (name %))) tiers)
        qualified (into (set (keys catalog)) (concat group-keys tier-keys))
        bare (group-by (comp :rule val) catalog)
        valid (into qualified (keep (fn [[rule matches]] (when (= 1 (count matches)) rule))) bare)]
    (when-not (map? rules)
      (invalid! ":rules map" rules valid))
    (reduce-kv
     (fn [resolved k level]
       (let [matches (get bare k)
             canonical (cond
                         (contains? qualified k) k
                         (= 1 (count matches)) (ffirst matches)
                         :else (invalid! "rule key (bare keys must be unique)" k valid))]
         (when-not (contains? levels level)
           (invalid! "rule level" level levels))
         (when (contains? resolved canonical)
           (invalid! "duplicate rule key" k valid))
         (assoc resolved canonical level)))
     {} rules)))

(defn- selected-level [rules k {:keys [group tier default]}]
  (get rules k
       (get rules (keyword (name group) "*")
            (get rules (when tier (keyword "tier" (name tier))) default))))

(defn- migration-rules [catalog input selected disabled]
  (merge
   (when (seq selected)
     (merge
      (into {} (map #(vector (keyword "tier" (name %)) :warning)) tiers)
      (into {} (mapcat (fn [token]
                         (cond
                           (= "all" token) (for [tier tiers] [(keyword "tier" (name tier)) :error])
                           (contains? tiers (keyword token)) [[(keyword "tier" token) :error]]
                           :else (for [[k {:keys [rule]}] catalog :when (= (keyword token) rule)] [k :error]))))
            (->tokens input))))
   (into {} (for [[k {:keys [rule]}] catalog :when (contains? (set disabled) rule)] [k :off]))))

(defn- deprecated-policy [catalog enabled-groups config options]
  (let [input (get options :fail-on (:fail-on config))
        tier-map (collect-rule->tier enabled-groups)
        {:keys [ok error]} (parse-fail-on input tier-map)
        disabled (get options :disabled-rules (:disabled-rules config))
        known (->> catalog vals (map :rule) set)]
    (when error
      (invalid! "--fail-on tokens" input (into (conj tiers :all) (keys tier-map)) (contains? options :fail-on)))
    (when-let [unknown (seq (remove known disabled))]
      (throw (ex-info (str "Unknown disabled rule ids: " (valid-values unknown (contains? options :disabled-rules))
                           ". Known rule ids: " (valid-values known (contains? options :disabled-rules))) {})))
    (let [rules (into {} (for [[k {:keys [rule tier default]}] catalog]
                           [k (cond
                                (contains? (set disabled) rule) :off
                                (and (seq ok) tier) (if (contains? ok rule) :error :warning)
                                :else default)]))]
      {:rules rules
       :fail-level (when (seq ok) :error)
       :migration (cond-> {:rules (migration-rules catalog input ok disabled)}
                    (seq ok) (assoc :fail-level :error))})))

(defn policy
  "Resolve both maps before merging, then apply specificity across the merged keys.

  Deprecated settings are translated once, so every consumer uses the same levels."
  ([groups config options baseline?]
   (policy groups config options baseline? groups))
  ([groups config options baseline? enabled-groups]
   (let [catalog (rule-catalog groups)
         legacy? (some (fn [m] (some #(contains? m %) [:fail-on :disabled-rules])) [config options])
         modern? (some (fn [m] (some #(contains? m %) [:rules :fail-level])) [config options])]
     (when (and legacy? modern?)
       (throw (ex-info (str "Cannot mix deprecated :fail-on/--fail-on or :disabled-rules/--disable-rules "
                            "with :rules/--rules or :fail-level/--fail-level.") {})))
     (doseq [[settings cli?] [[config false] [options true]]
             :when (contains? settings :fail-level)]
       (when-not (contains? fail-levels (:fail-level settings))
         (invalid! "fail level" (:fail-level settings) fail-levels cli?)))
     (let [{legacy-rules :rules
            legacy-fail :fail-level
            migration :migration} (when legacy? (deprecated-policy catalog enabled-groups config options))
           rules (if legacy?
                   legacy-rules
                   (merge (resolve-rules catalog (get config :rules {}))
                          (resolve-rules catalog (get options :rules {}))))
           fail-level (if legacy?
                        (or legacy-fail (if baseline? :info :error))
                        (get options :fail-level (get config :fail-level (if baseline? :info :error))))
           qualified (into {} (for [[k data] catalog] [k (selected-level rules k data)]))
           unique-rules (->> catalog
                             (group-by (comp :rule val))
                             (into {} (keep (fn [[rule matches]]
                                              (when (= 1 (count matches)) [rule (ffirst matches)])))))
           current (into qualified (map (fn [[rule k]] [rule (get qualified k)])) unique-rules)]
       (when legacy?
         (binding [*out* *err* *print-namespace-maps* false]
           (println (str "WARN: :fail-on/--fail-on and :disabled-rules/--disable-rules are deprecated. Use "
                         (pr-str migration) "."))))
       {:levels current
        :rules rules
        :fail-level fail-level
        :legacy-baseline? (boolean (and legacy? baseline? legacy-fail))}))))

(def ^:private level-rank {:off -1
                           :info 0
                           :warning 1
                           :error 2})

(defn blocking? [policy rule]
  (>= (get level-rank (get (:levels policy) rule :off))
      (get level-rank (:fail-level policy))))

(defn blocking-identity? [policy identity]
  (if-let [keys (get (:identity-keys policy) identity)]
    (boolean (some #(blocking? policy %) keys))
    (blocking? policy (:rule identity))))

(defn label [policy rule]
  (let [level (get (:levels policy) rule)]
    (cond
      (blocking? policy rule) "error"
      (and (:legacy-baseline? policy) (= :info level)) "warning"
      :else (name level))))

(defn blocking-rules [policy]
  (->> policy :levels keys (into #{} (filter #(blocking? policy %)))))

(defn off-rules [policy]
  (into #{} (keep (fn [[rule level]] (when (= :off level) rule))) (:levels policy)))

(defn count-by-fail-on
  "Return {:blocking N :warning M} for issues across the given `results`.

  Each entry in `results` is a group result map (rule-key -> items vector).
  Issues whose rule is in `fail-on-rules` count as blocking; the rest as warning.
  An empty `fail-on-rules` counts every issue as blocking (matches the
  default-fail-on-everything behavior)."
  [results fail-on-rules]
  (let [policy? (map? fail-on-rules)
        rules (if policy? (blocking-rules fail-on-rules) fail-on-rules)
        has-fail-on? (or policy? (seq rules))]
    (reduce
     (fn [acc result]
       (reduce-kv
        (fn [acc rule-key items]
          (if (and (sequential? items) (seq items))
            (if (or (not has-fail-on?) (contains? rules rule-key))
              (update acc :blocking + (count items))
              (update acc :warning + (count items)))
            acc))
        acc
        result))
     {:blocking 0
      :warning 0}
     results)))

(def ^:private tier-order
  "Display order for tiers in list-rules output."
  [:bugs :deprecations :cleanup :info-only])

(defn list-rules
  "Return a map of tier -> sorted seq of {:rule :group :platforms :suggestion :docs :disabled?} entries.
  Rules absent from a group's rule->tier go under :info-only."
  ([groups] (list-rules groups #{}))
  ([groups disabled-rules]
   (let [entries (for [g groups
                       :let [gid (group/group-id g)
                             tier-map (group/rule->tier g)
                             suggs (group/suggestions g)]
                       [rule suggestion] suggs]
                   {:rule rule
                    :key (keyword (name gid) (name rule))
                    :default-level (get (group/default-levels g) rule)
                    :level (if (map? disabled-rules)
                             (get (:levels disabled-rules) (rule-key g rule))
                             (if (contains? disabled-rules rule) :off (get (group/default-levels g) rule)))
                    :disabled? (if (map? disabled-rules)
                                 (contains? (off-rules disabled-rules) (rule-key g rule))
                                 (contains? disabled-rules rule))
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
                                   "info-only:"
                                   (str (name tier) ":")))]
                      (for [{:keys [rule key group platforms suggestion docs disabled? default-level level]} entries]
                        (cond-> (format "  %-25s (%s)  [%-9s]  %s"
                                        (str rule)
                                        (name group)
                                        (->> platforms (map name) sort (str/join ", "))
                                        (truncate suggestion 80))
                          key (str " [" key " default " default-level " current " level "]")
                          disabled? (str " [disabled]")
                          docs (str "\n      " docs))))]
     line)))
