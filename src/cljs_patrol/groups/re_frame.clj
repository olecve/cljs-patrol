(ns cljs-patrol.groups.re-frame
  "Re-frame rule group: detects unused and phantom subscriptions and events."
  (:require
   [cljs-patrol.group :as group]
   [cljs-patrol.parser :as parser]
   [clojure.string :as str]
   [rewrite-clj.zip :as z]))

(def ^:private decl-fn->type
  {"reg-sub" :sub
   "reg-event-db" :event
   "reg-event-fx" :event
   "reg-event-ctx" :event
   "reg-fx" :fx
   "reg-cofx" :cofx})

(def ^:private dispatch-fns #{"dispatch" "dispatch-sync"})

(def ^:private http-callback-keys #{":on-success" ":on-failure" ":on-error"})

(def ^:private known-1-arity-fns
  "Built-in 1-arity functions commonly misused with `:=>` sugar in reg-sub.
  When the sub's body is a single 1-arity fn, the correct sugar is `:->`
  (which calls it with one arg); `:=>` calls it with two args, and CLJS
  silently ignores the extra one."
  #{"first" "second" "last" "ffirst" "fnext" "next" "rest" "butlast"
    "count" "empty" "seq" "vec" "set" "sort" "sort-by"
    "keys" "vals" "name" "namespace" "key" "val"
    "empty?" "nil?" "some?" "any?" "boolean" "not" "true?" "false?"
    "inc" "dec" "pos?" "neg?" "zero?" "abs"
    "identity"
    "reverse" "shuffle" "frequencies" "flatten" "distinct"})

(defn- find-=>-1-arity-misuse
  "Walk `reg-sub` siblings looking for `:=> SYM` where SYM is in known-1-arity-fns.
  Returns the name string of the misused fn (or nil)."
  [reg-sub-loc]
  (loop [cur (z/down reg-sub-loc)]
    (cond
      (nil? cur) nil

      (and (parser/kw-node? cur) (= ":=>" (parser/raw cur)))
      (let [next-loc (z/right cur)
            next-name (when (and next-loc (= :token (z/tag next-loc)))
                        (parser/sym-name next-loc))]
        (if (contains? known-1-arity-fns next-name)
          next-name
          (recur (z/right cur))))

      :else
      (recur (z/right cur)))))

(defn- fn-form?
  "True if `loc` is a list whose first child is `fn` or `fn*`."
  [loc]
  (and loc
       (= :list (z/tag loc))
       (let [head (z/down loc)]
         (and head
              (= :token (z/tag head))
              (#{"fn" "fn*"} (parser/sym-name head))))))

(defn- last-fn-form
  "Return the last child of `loc` that is a (fn ...) form, or nil."
  [loc]
  (loop [cur (z/down loc)
         found nil]
    (if (nil? cur)
      found
      (recur (z/right cur)
             (if (fn-form? cur) cur found)))))

(defn- last-sibling [loc]
  (loop [cur loc
         last-loc loc]
    (let [nxt (z/right cur)]
      (if (nil? nxt)
        last-loc
        (recur nxt nxt)))))

(defn- fn-body-last [fn-loc]
  (when-let [args-loc (some-> (z/down fn-loc) z/right)]
    (when (= :vector (z/tag args-loc))
      (some-> (z/right args-loc) last-sibling))))

(defn- classify-event-fx-return
  "Inspect `reg-event-fx` body's last expression.
  Returns :empty when it's an empty map or nil literal, :db-only when it's a
  map whose only key is :db, otherwise nil."
  [reg-event-fx-loc]
  (when-let [fn-loc (last-fn-form reg-event-fx-loc)]
    (when-let [body-last (fn-body-last fn-loc)]
      (cond
        (and (= :token (z/tag body-last))
             (= "nil" (parser/raw body-last)))
        :empty

        (= :map (z/tag body-last))
        (let [keys-set (->> (z/child-sexprs body-last)
                            (take-nth 2)
                            set)]
          (cond
            (empty? keys-set) :empty
            (= #{:db} keys-set) :db-only))))))

(defn- reg-event-db-empty-return?
  "True if `reg-event-db`'s last fn body returns nil or {}.
  Such a handler clobbers the entire app-db, which is almost always a mistake."
  [reg-event-db-loc]
  (when-let [fn-loc (last-fn-form reg-event-db-loc)]
    (when-let [body-last (fn-body-last fn-loc)]
      (or (and (= :token (z/tag body-last))
               (= "nil" (parser/raw body-last)))
          (and (= :map (z/tag body-last))
               (empty? (z/child-sexprs body-last)))))))

(defn- db-keyed-map? [loc]
  (and (= :map (z/tag loc))
       (try
         (contains? (->> (z/child-sexprs loc)
                         (take-nth 2)
                         set)
                    :db)
         (catch Exception _ false))))

(defn- collect-tail-locs
  "Return all tail-position locs reachable from `loc` through control-flow forms.

  Unwraps let, do, if, when at the structural top; does NOT recurse into
  nested fn forms, so the inner accumulator in `(reduce (fn [db item] ...) db
  items)` is not visited. Stops at the first non-control-flow form."
  [loc]
  (if-not (and loc (= :list (z/tag loc)))
    (when loc [loc])
    (let [op (parser/sym-name (z/down loc))]
      (cond
        (#{"let" "let*" "letfn" "binding" "when-let" "if-let" "when-some" "if-some"} op)
        (some-> loc z/down z/right z/right last-sibling collect-tail-locs)

        (= "do" op)
        (some-> loc z/down z/right last-sibling collect-tail-locs)

        (#{"when" "when-not" "when-first"} op)
        (some-> loc z/down z/right z/right last-sibling collect-tail-locs)

        (#{"if" "if-not"} op)
        (let [then-loc (some-> loc z/down z/right z/right)
              else-loc (some-> then-loc z/right)]
          (concat (collect-tail-locs then-loc)
                  (when else-loc (collect-tail-locs else-loc))))

        :else [loc]))))

(defn- reg-event-db-returning-effects?
  "True if a `reg-event-db` handler tail-returns a `:db`-keyed map literal.

  Such a handler returns an effects-style map: the map silently replaces
  app-db and every extra effect key (`:dispatch`, `:fx`, ...) is dropped.
  Almost always a bug; switch to `reg-event-fx`."
  [reg-event-db-loc]
  (when-let [fn-loc (last-fn-form reg-event-db-loc)]
    (when-let [body-last (fn-body-last fn-loc)]
      (boolean (some db-keyed-map? (collect-tail-locs body-last))))))

(defn- top-level? [loc]
  (= :forms (some-> loc z/up z/tag)))

(defn- find-reg-fx-handler-name
  "Name the unqualified symbol a top-level `(reg-fx ::key f)` registers as its handler, or nil."
  [reg-fx-loc]
  (when-let [handler-loc (some-> reg-fx-loc z/down z/right z/right)]
    (when (and (top-level? reg-fx-loc)
               (not (str/includes? (parser/raw handler-loc) "/")))
      (parser/sym-name handler-loc))))

(defn- find-public-defn-name
  "Name the var a top-level `(defn f ...)` defines, or nil when metadata or an attr-map may make it private."
  [list-loc]
  (when-let [name-loc (some-> list-loc z/down z/right)]
    (let [[after-name after-docstring] (parser/right-siblings name-loc)
          attr-map-loc (if (string? (try (z/sexpr after-name) (catch Exception _ nil))) after-docstring after-name)]
      (when (and (top-level? list-loc)
                 (not= :map (some-> attr-map-loc z/tag)))
        (parser/sym-name name-loc)))))

(defn- handle-list
  "Detect re-frame declarations and usages from list nodes.
  Handles: reg-sub, reg-event-*, reg-fx, reg-cofx, subscribe, dispatch, dispatch-sync, and top-level ns and defn."
  [loc ns-info file]
  (let [op-token (z/down loc)
        operator (parser/sym-name op-token)
        row (parser/position-row loc)]
    (cond
      (and (#{"ns" "in-ns"} operator) (top-level? loc))
      {:decls []
       :dynamics []
       :usages [{:type ::ns-form
                 :file file}]}

      (= "defn" operator)
      (when-let [fn-name (find-public-defn-name loc)]
        {:decls []
         :dynamics []
         :usages [{:type ::public-defn
                   :fn fn-name
                   :file file}]})

      (contains? decl-fn->type operator)
      (let [kw-loc (z/right (z/down loc))
            decl-type (get decl-fn->type operator)]
        (when (parser/kw-node? kw-loc)
          (when-let [resolved (parser/resolve-kw-at kw-loc ns-info)]
            (let [misused-fn (when (= "reg-sub" operator)
                               (find-=>-1-arity-misuse loc))
                  event-fx-shape (when (= "reg-event-fx" operator)
                                   (classify-event-fx-return loc))
                  event-db-empty? (when (= "reg-event-db" operator)
                                    (reg-event-db-empty-return? loc))
                  event-db-effects? (when (= "reg-event-db" operator)
                                      (reg-event-db-returning-effects? loc))
                  fx-fn (when (= "reg-fx" operator)
                          (find-reg-fx-handler-name loc))
                  base {:decls [{:kw resolved
                                 :type decl-type
                                 :file file
                                 :row (parser/position-row kw-loc)}]
                        :usages []
                        :dynamics []}]
              (cond-> base
                misused-fn
                (update :usages conj {:kw resolved
                                      :type :sugar-mismatch
                                      :fn misused-fn
                                      :file file
                                      :row (parser/position-row kw-loc)})

                event-fx-shape
                (update :usages conj {:kw resolved
                                      :type (case event-fx-shape
                                              :db-only :event-fx-db-only
                                              :empty :event-fx-empty)
                                      :file file
                                      :row (parser/position-row kw-loc)})

                event-db-empty?
                (update :usages conj {:kw resolved
                                      :type :event-db-empty
                                      :file file
                                      :row (parser/position-row kw-loc)})

                event-db-effects?
                (update :usages conj {:kw resolved
                                      :type :event-db-returning-effects
                                      :file file
                                      :row (parser/position-row kw-loc)})

                fx-fn
                (update :usages conj {:kw resolved
                                      :type ::reg-fx-fn
                                      :fn fx-fn
                                      :file file
                                      :row (parser/position-row kw-loc)}))))))

      (= "subscribe" operator)
      (let [vec-loc (z/right (z/down loc))]
        (when (= :vector (z/tag vec-loc))
          (let [{:keys [dynamic? kw]} (parser/extract-kw-at vec-loc ns-info)]
            (if dynamic?
              {:decls []
               :usages []
               :dynamics [{:form (parser/raw loc)
                           :file file
                           :row row}]}
              {:decls []
               :dynamics []
               :usages (when kw [{:kw kw
                                  :type :sub
                                  :file file
                                  :row row}])}))))

      (contains? dispatch-fns operator)
      (let [vec-loc (z/right (z/down loc))]
        (when (= :vector (z/tag vec-loc))
          (let [{:keys [dynamic? kw]} (parser/extract-kw-at vec-loc ns-info)]
            (if dynamic?
              {:decls []
               :usages []
               :dynamics [{:form (parser/raw loc)
                           :file file
                           :row row}]}
              {:decls []
               :dynamics []
               :usages (when kw [{:kw kw
                                  :type :event
                                  :file file
                                  :row row}])})))))))

(defn- handle-vector
  "Detect event usages from :fx tuple vectors.
  Handles: [:dispatch [::kw]] / [:dispatch-n [[::kw]...]] / [:dispatch-later {:dispatch [::kw]}]."
  [loc ns-info file]
  (let [first-elem (z/down loc)
        row (parser/position-row loc)]
    (when (parser/kw-node? first-elem)
      (let [first-raw (parser/raw first-elem)]
        (cond
          ;; [:dispatch [::kw args...]]
          (= ":dispatch" first-raw)
          (when-let [vec-loc (z/right first-elem)]
            (when (= :vector (z/tag vec-loc))
              (let [{:keys [dynamic? kw]} (parser/extract-kw-at vec-loc ns-info)]
                (if dynamic?
                  {:decls []
                   :usages []
                   :dynamics [{:form (parser/raw loc)
                               :file file
                               :row row}]}
                  (when kw {:decls []
                            :dynamics []
                            :usages [{:kw kw
                                      :type :event
                                      :file file
                                      :row row}]})))))

          ;; [:dispatch-n [[::kw1] [::kw2] ...]]
          (= ":dispatch-n" first-raw)
          (when-let [events-loc (z/right first-elem)]
            (when (= :vector (z/tag events-loc))
              (let [usages (loop [ev-loc (z/down events-loc) acc []]
                             (if (nil? ev-loc)
                               acc
                               (let [result (when (= :vector (z/tag ev-loc))
                                              (parser/extract-kw-at ev-loc ns-info))]
                                 (if (and result (not (:dynamic? result)) (:kw result))
                                   (recur (z/right ev-loc)
                                          (conj acc {:kw (:kw result)
                                                     :type :event
                                                     :file file
                                                     :row row}))
                                   (recur (z/right ev-loc) acc)))))]
                {:decls []
                 :dynamics []
                 :usages usages})))

          ;; [:dispatch-later {:ms N :dispatch [::kw]}]
          (= ":dispatch-later" first-raw)
          (when-let [map-loc (z/right first-elem)]
            (when (= :map (z/tag map-loc))
              (loop [kv-loc (z/down map-loc)]
                (when kv-loc
                  (if (and (parser/kw-node? kv-loc) (= ":dispatch" (parser/raw kv-loc)))
                    (when-let [v-loc (z/right kv-loc)]
                      (when (= :vector (z/tag v-loc))
                        (let [{:keys [dynamic? kw]} (parser/extract-kw-at v-loc ns-info)]
                          (if dynamic?
                            {:decls []
                             :usages []
                             :dynamics [{:form (parser/raw loc)
                                         :file file
                                         :row row}]}
                            (when kw {:decls []
                                      :dynamics []
                                      :usages [{:kw kw
                                                :type :event
                                                :file file
                                                :row row}]})))))
                    (recur (z/right kv-loc))))))))))))

(defn- handle-token
  "Detect usages from keyword tokens.
  Handles: :<- signal inputs in reg-sub, :on-success/:on-failure/:on-error http callbacks."
  [loc ns-info file]
  (when (parser/kw-node? loc)
    (let [raw-str (parser/raw loc)
          row (parser/position-row loc)]
      (cond
        ;; :<- [::dep-kw] — subscription signal input in reg-sub
        (= ":<-" raw-str)
        (when-let [vec-loc (z/right loc)]
          (when (= :vector (z/tag vec-loc))
            (let [{:keys [dynamic? kw]} (parser/extract-kw-at vec-loc ns-info)]
              (when (and (not dynamic?) kw)
                {:decls []
                 :dynamics []
                 :usages [{:kw kw
                           :type :sub
                           :file file
                           :row row}]}))))

        ;; :dispatch-n — deprecated effect, use :fx instead
        (= ":dispatch-n" raw-str)
        {:decls []
         :usages []
         :dynamics [{:type :deprecated
                     :effect ":dispatch-n"
                     :form raw-str
                     :file file
                     :row row}]}

        ;; :on-success / :on-failure / :on-error [::event-kw] — http effect callbacks
        (contains? http-callback-keys raw-str)
        (when-let [vec-loc (z/right loc)]
          (when (= :vector (z/tag vec-loc))
            (let [{:keys [dynamic? kw]} (parser/extract-kw-at vec-loc ns-info)]
              (when (and (not dynamic?) kw)
                {:decls []
                 :dynamics []
                 :usages [{:kw kw
                           :type :event
                           :file file
                           :row row}]}))))))))

(defn- find-duplicates [decls]
  (->> decls
       (group-by :kw)
       (filter #(> (count (val %)) 1))
       (mapcat val)
       vec))

(defn- analyze* [{:keys [declarations declarations-in-run dynamic-sites file-key usages usages-in-run reportable-file?]}]
  (let [representatives (fn [items]
                          (parser/distinct-by :kw (filter (comp (or reportable-file? (constantly true)) :file) items)))
        local-files (->> (concat declarations usages dynamic-sites)
                         (map :file)
                         set)
        site (juxt (comp (or file-key identity) :file) :row)
        declarations (sort-by site (or declarations-in-run declarations))
        usages (sort-by site (or usages-in-run usages))
        sub-decls (filter #(= :sub (:type %)) declarations)
        event-decls (filter #(= :event (:type %)) declarations)

        sub-usage-kws (->> usages (filter #(= :sub (:type %))) (map :kw) set)
        event-usage-kws (->> usages (filter #(= :event (:type %))) (map :kw) set)

        unused-subs (remove #(contains? sub-usage-kws (:kw %)) sub-decls)
        unused-events (remove #(contains? event-usage-kws (:kw %)) event-decls)

        declared-sub-kws (->> sub-decls
                              (map :kw)
                              set)
        declared-event-kws (->> event-decls
                                (map :kw)
                                set)

        phantom-subs (->> usages
                          (filter #(= :sub (:type %)))
                          (remove #(contains? declared-sub-kws (:kw %))))
        phantom-events (->> usages
                            (filter #(= :event (:type %)))
                            (remove #(contains? declared-event-kws (:kw %))))

        deprecated-effects (filter #(= :deprecated (:type %)) dynamic-sites)
        dynamic-dispatch (remove #(= :deprecated (:type %)) dynamic-sites)
        sugar-mismatches (filter #(= :sugar-mismatch (:type %)) usages)
        event-fx-db-only (filter #(= :event-fx-db-only (:type %)) usages)
        event-fx-empty (filter #(= :event-fx-empty (:type %)) usages)
        event-db-empty (filter #(= :event-db-empty (:type %)) usages)
        event-db-returning-effects (filter #(= :event-db-returning-effects (:type %)) usages)
        multi-ns-files (->> usages (filter #(= ::ns-form (:type %))) (map :file) frequencies
                            (keep (fn [[file n]] (when (< 1 n) file))) set)
        public-defns (->> usages (filter #(= ::public-defn (:type %))) (map (juxt :file :fn)) set)
        reg-fx-public-fn (->> usages
                              (filter #(= ::reg-fx-fn (:type %)))
                              (remove #(contains? multi-ns-files (:file %)))
                              (filter #(contains? public-defns ((juxt :file :fn) %)))
                              (map #(assoc % :hint (str (:fn %) " is public. Inline it into reg-fx and dispatch an event "
                                                        "that returns the fx."))))]
    (update-vals
     {:duplicate-subs (find-duplicates sub-decls)
      :duplicate-events (find-duplicates event-decls)
      :unused-subs (representatives unused-subs)
      :unused-events (representatives unused-events)
      :phantom-subs (representatives phantom-subs)
      :phantom-events (representatives phantom-events)
      :deprecated-effects deprecated-effects
      :dynamic-sites dynamic-dispatch
      :reg-sub-=>-1-arity (representatives sugar-mismatches)
      :reg-event-fx-db-only (representatives event-fx-db-only)
      :reg-event-fx-empty (representatives event-fx-empty)
      :reg-event-db-empty (representatives event-db-empty)
      :reg-event-db-returning-effects (representatives event-db-returning-effects)
      :reg-fx-public-fn (representatives reg-fx-public-fn)}
     #(filterv (fn [item] (contains? local-files (:file item))) %))))

(defn- summary-lines*
  [{:keys [deprecated-effects duplicate-events duplicate-subs dynamic-sites
           phantom-events phantom-subs unused-events unused-subs
           reg-sub-=>-1-arity reg-event-fx-db-only reg-event-fx-empty
           reg-event-db-empty reg-event-db-returning-effects reg-fx-public-fn]}]
  [["Duplicate subscriptions:" (count duplicate-subs)]
   ["Duplicate events:" (count duplicate-events)]
   ["Unused subscriptions:" (count unused-subs)]
   ["Unused events:" (count unused-events)]
   ["Phantom subscriptions:" (count phantom-subs)]
   ["Phantom events:" (count phantom-events)]
   ["Deprecated effects:" (count deprecated-effects)]
   ["reg-sub :=> with 1-arity fn:" (count reg-sub-=>-1-arity)]
   ["reg-event-fx returns only :db:" (count reg-event-fx-db-only)]
   ["reg-event-fx empty effects:" (count reg-event-fx-empty)]
   ["reg-event-db clobbers db:" (count reg-event-db-empty)]
   ["reg-event-db returns effects map:" (count reg-event-db-returning-effects)]
   ["reg-fx registers a public fn:" (count reg-fx-public-fn)]
   ["Dynamic sites:" (count dynamic-sites)]])

(defn- failed?* [{:keys [deprecated-effects duplicate-events duplicate-subs unused-events unused-subs
                         reg-event-db-returning-effects]}]
  (or (seq duplicate-subs) (seq duplicate-events)
      (seq unused-subs) (seq unused-events)
      (seq deprecated-effects)
      (seq reg-event-db-returning-effects)))

(defrecord ReFrameGroup []
  group/RuleGroup
  (group-id [_] :re-frame)
  (group-name [_] "Re-frame")
  (parse-handlers [_]
    {:handle-list handle-list
     :handle-vector handle-vector
     :handle-token handle-token})
  (analyze [_ data] (analyze* data))
  (summary-lines [_ result] (summary-lines* result))
  (failed? [_ result] (failed?* result))
  (suggestions [_]
    {:duplicate-subs
     "Two reg-sub calls share one keyword, so the second silently replaces the first. Remove the duplicate."
     :duplicate-events
     "Two reg-event-* calls share one keyword, so the second silently replaces the first. Remove the duplicate."
     :unused-subs
     "Nothing subscribes to this reg-sub. Remove it, or subscribe to it where the value is needed."
     :unused-events
     "Nothing dispatches this event. Remove its reg-event-*, or dispatch it where it should fire."
     :phantom-subs
     (str "Nothing registers this subscription with reg-sub, usually a keyword typo or a wrong namespace alias. Fix the "
          "keyword at the subscribe call.")
     :phantom-events
     "Nothing registers this event with reg-event-*. Fix the keyword at the dispatch call, or add the missing reg-event-*."
     :deprecated-effects
     ":dispatch-n is deprecated. Replace it with :fx, one [:dispatch event] tuple per event."
     :dynamic-sites
     (str "This dispatch or subscribe uses a computed keyword the tool cannot resolve. Check by hand that it reaches the "
          "right handler.")
     :reg-sub-=>-1-arity
     (str ":=> calls its fn with the signal value and the query vector's parameters, which a one-argument fn "
          "silently drops. Use :->, which passes the signal value alone.")
     :reg-event-fx-db-only
     "This reg-event-fx returns only :db. Use reg-event-db, whose handler returns the new db directly."
     :reg-event-fx-empty
     (str "This reg-event-fx returns nil or an empty effects map, so it does nothing. Remove it, or return the effects it "
          "was meant to.")
     :reg-event-db-empty
     (str "This reg-event-db returns nil or {}, which wipes the whole app-db. Return the changed db, such as "
          "(assoc db :panel nil), or a named initial value for a deliberate reset.")
     :reg-event-db-returning-effects
     (str "This reg-event-db returns an effects map like {:db ... :dispatch ...}, which becomes the whole app-db "
          "while the effects are dropped. Use reg-event-fx.")
     :reg-fx-public-fn
     (str "This reg-fx registers a public fn, so code can call it directly and skip the fx. Inline the fn into "
          "reg-fx, and dispatch an event that returns the fx where a plain fn needs the side effect.")})
  (docs-anchors [_]
    {:deprecated-effects "deprecated-effects"
     :duplicate-events "duplicate-events"
     :duplicate-subs "duplicate-subscriptions"
     :dynamic-sites "dynamic-dispatchsubscribe-sites"
     :phantom-events "phantom-events"
     :phantom-subs "phantom-subscriptions"
     :reg-event-db-empty "reg-event-db-empty"
     :reg-event-db-returning-effects "reg-event-db-returning-effects"
     :reg-event-fx-db-only "reg-event-fx-db-only"
     :reg-event-fx-empty "reg-event-fx-empty"
     :reg-fx-public-fn "reg-fx-with-a-public-fn"
     :reg-sub-=>-1-arity "reg-sub--with-a-1-arity-fn"
     :unused-events "unused-events"
     :unused-subs "unused-subscriptions"})
  (rule->tier [_]
    {:duplicate-subs :bugs
     :duplicate-events :bugs
     :reg-event-fx-empty :bugs
     :reg-event-db-empty :bugs
     :reg-event-db-returning-effects :bugs
     :deprecated-effects :deprecations
     :reg-sub-=>-1-arity :cleanup
     :reg-event-fx-db-only :cleanup
     :reg-fx-public-fn :cleanup
     :unused-subs :cleanup
     :unused-events :cleanup
     :phantom-subs :cleanup
     :phantom-events :cleanup})
  (default-levels [_]
    {:duplicate-subs :error
     :duplicate-events :error
     :reg-event-fx-empty :warning
     :reg-event-db-empty :warning
     :reg-event-db-returning-effects :error
     :deprecated-effects :error
     :reg-sub-=>-1-arity :warning
     :reg-event-fx-db-only :warning
     :reg-fx-public-fn :warning
     :unused-subs :error
     :unused-events :error
     :phantom-subs :warning
     :phantom-events :warning
     :dynamic-sites :info})
  (platforms [_] #{:cljs})
  (file-extensions [_] #{".cljs" ".cljc"}))

(def group (->ReFrameGroup))
