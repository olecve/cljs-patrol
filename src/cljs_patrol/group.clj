(ns cljs-patrol.group
  "Protocol defining the interface for cljs-patrol rule groups."
  (:require
   [clojure.java.io :as io]
   [clojure.set :as set]
   [clojure.string :as str]))

(defprotocol RuleGroup
  "Interface for a static analysis rule group."
  (group-id [g] "Keyword identifier, e.g. :re-frame.")
  (group-name [g] "Human-readable name, e.g. \"Re-frame\".")
  (parse-handlers [g] "Map of parser handler fns: {:handle-file f :handle-list f :handle-vector f :handle-token f}.

                      `:handle-file` is called once per file with its first top-level form, for a rule
                      reading what the zipper skips, such as comments.")
  (analyze [g parsed-data] "Compute violations from parsed data. Returns a result map.")
  (summary-lines [g result] "Return [[label count] ...].")
  (failed? [g result] "Return truthy if the result warrants a non-zero exit code.")
  (suggestions [g] "Map of issue-key -> fix suggestion string.")
  (docs-anchors [g] "Map of issue-key -> anchor of the rule's heading on its docs page, docs/rules/<group-id>.md.")
  (rule->tier [g] "Map of rule->tier (:bugs, :deprecations, :cleanup). Rules absent are info-only.")
  (default-levels [g] "Map of every rule to its explicit default level, :off only for an experimental rule.")
  (platforms [g] "Default platform set for the group's rules.")
  (file-extensions [g] "Set of file extensions (e.g. #{\".cljs\" \".cljc\"}) this group applies to."))

(defprotocol RulePlatforms
  (rule-platforms [g] "Map of known rule keys to platform sets that override the group default."))

(extend-protocol RulePlatforms
  Object
  (rule-platforms [_] {}))

(defprotocol RuleExperimental
  (experimental-rules [g] "Set of rules that report nothing until `:rules` names them, and may change in any release."))

(extend-protocol RuleExperimental
  Object
  (experimental-rules [_] #{}))

(defn experimental? [g rule]
  (contains? (experimental-rules g) rule))

(defn validate-experimental
  "Check that each experimental rule is a known rule whose default level is `:off`, and that no other rule is off."
  [g]
  (let [defaults (default-levels g)]
    (doseq [rule (experimental-rules g)]
      (when-not (contains? defaults rule)
        (throw (ex-info "Experimental rule is unknown." {:group (group-id g)
                                                         :rule rule}))))
    (doseq [[rule level] defaults]
      (when-not (= (experimental? g rule) (= :off level))
        (throw (ex-info "An experimental rule defaults to :off, and only an experimental rule does."
                        {:group (group-id g)
                         :rule rule
                         :default level}))))))

(defn platforms-for-rule [g rule]
  (get (rule-platforms g) rule (platforms g)))

(defn validate-platforms [g]
  (let [rules (rule->tier g)
        default (platforms g)]
    (when-not (and (set? default) (seq default) (every? #{:clj :cljs} default))
      (throw (ex-info "Group needs a non-empty set of clj/cljs platforms."
                      {:group (group-id g)
                       :platforms default})))
    (doseq [[rule overridden] (rule-platforms g)]
      (when-not (contains? rules rule)
        (throw (ex-info "Platform override names an unknown rule."
                        {:group (group-id g)
                         :rule rule})))
      (when-not (and (set? overridden) (set/subset? overridden (platforms g)) (not= overridden (platforms g)))
        (throw (ex-info "Platform override must narrow its group's platforms, so only a group for both platforms has one."
                        {:group (group-id g)
                         :rule rule
                         :platforms overridden
                         :group-platforms (platforms g)}))))
    (doseq [rule (keys rules)
            :let [supported (platforms-for-rule g rule)]]
      (when-not (seq supported)
        (throw (ex-info "Rule needs a non-empty set of clj/cljs platforms."
                        {:group (group-id g)
                         :rule rule
                         :platforms supported}))))))

(defn filter-platforms
  "Keep findings supported on their file's platform, preserving result metadata and finding identities.

  Language groups read all written branches of `.cljc`, so either platform keeps a finding there."
  [g result]
  (into {}
        (map (fn [[rule items]]
               (let [supported (platforms-for-rule g rule)]
                 [rule (if (sequential? items)
                         (filterv (fn [{:keys [file]}]
                                    (or (nil? file)
                                        (some supported
                                              (case (re-find #"\.[^.]+$" file)
                                                ".clj" [:clj]
                                                ".cljs" [:cljs]
                                                ".cljc" [:clj :cljs]
                                                []))))
                                  items)
                         items)])))
        result))

(def cljs-extensions
  "What a group reads when it is a ClojureScript rule group, which is nearly all of them."
  #{".cljs" ".cljc"})

(defn extensions-for
  "Extension set for a group that can also read `.clj` under the experimental mode.
  Computed once per group rather than per `file-extensions` call, which the parser makes
  for every group on every file."
  [clj?]
  (cond-> cljs-extensions clj? (conj ".clj")))

(def tool-version
  "The released version this build carries, or \"dev\" for a build from source."
  (or (some-> (io/resource "cljs_patrol/VERSION") #_{:clj-kondo/ignore [:discouraged-var]} slurp str/trim not-empty)
      "dev"))

(defn docs-ref
  "Name the git ref whose docs describe `version`: its release tag, or main for a dev build."
  [version]
  (if (= "dev" version) "main" (str "v" version)))

(defn docs-url
  "Build the URL of a rule's section in the docs of the version running, or nil for a rule without one."
  [g rule]
  (when-let [anchor (get (docs-anchors g) rule)]
    (str "https://github.com/olecve/cljs-patrol/blob/" (docs-ref tool-version)
         "/docs/rules/" (name (group-id g)) ".md#" anchor)))

(defn docs-urls
  "Map every rule of the group that has a docs section to its URL."
  [g]
  (into {} (keep (fn [rule] (some->> (docs-url g rule) (vector rule)))) (keys (docs-anchors g))))

(defn guides
  "Map every rule of the group to what a report prints above its findings: {:text suggestion :docs url}."
  [g]
  (let [urls (docs-urls g)]
    (into {} (map (fn [[rule text]] [rule {:text text
                                           :docs (get urls rule)}]))
          (suggestions g))))
