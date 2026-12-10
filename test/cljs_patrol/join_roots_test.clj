(ns cljs-patrol.join-roots-test
  (:require
   [cljs-patrol.core :as core]
   [cljs-patrol.groups.idioms :as idioms]
   [cljs-patrol.groups.re-frame :as re-frame]
   [cljs-patrol.groups.reagent :as reagent]
   [cljs-patrol.groups.spade :as spade]
   [cljs-patrol.memory-fs :as memory-fs]
   [cljs-patrol.timings :as timings]
   [clojure.test :refer [deftest is]]))

(defn- root-results
  ([rule-group files roots] (root-results rule-group files roots nil))
  ([rule-group files roots report-files]
   (with-open [file-system (memory-fs/unix)]
     (doseq [[file source] files]
       (memory-fs/write! (memory-fs/path file-system (str "/work/" file)) source))
     (let [sources (mapv #(memory-fs/typed (memory-fs/path file-system (str "/work/" %))) roots)]
       (binding [*err* (java.io.StringWriter.)]
         (mapv #(first (:group-results %)) (core/run-all sources [rule-group] nil 1 report-files)))))))

(deftest event-dispatched-across-roots
  (let [results (root-results re-frame/group
                              {"src/events.cljs" "(ns app.events) (reg-event-db ::save (fn [db _] db))"
                               "test/events_test.cljs"
                               "(ns app.events-test (:require [app.events :as events])) (dispatch [::events/save])"}
                              ["src" "test"])]
    (is (= [[] []] (mapv :unused-events results))
        "dispatch in another root uses registration")
    (is (= [[] []] (mapv :phantom-events results))
        "registration in another root resolves dispatch")))

(deftest subscription-used-across-roots
  (let [results (root-results re-frame/group
                              {"src/subs.cljs" "(ns app.subs) (reg-sub ::total (fn [db] (:total db)))"
                               "test/subs_test.cljs"
                               "(ns app.subs-test (:require [app.subs :as subs])) (subscribe [::subs/total])"}
                              ["src" "test"])]
    (is (= [[] []] (mapv :unused-subs results))
        "subscription in another root uses registration")
    (is (= [[] []] (mapv :phantom-subs results))
        "registration in another root resolves subscription")))

(deftest unregistered-dispatch-stays-in-own-root
  (let [results (root-results re-frame/group
                              {"src/events.cljs" "(ns app.events)"
                               "test/events_test.cljs" "(ns app.events-test) (dispatch [:missing])"}
                              ["src" "test"])]
    (is (= [0 1] (mapv #(count (:phantom-events %)) results))
        "phantom dispatch appears once in its root")
    (is (= ["/work/test/events_test.cljs"] (->> results second :phantom-events (mapv :file)))
        "phantom dispatch retains source file")))

(deftest unused-registration-stays-in-own-root
  (let [results (root-results re-frame/group
                              {"src/events.cljs" "(ns app.events) (reg-event-db ::unused (fn [db _] db))"
                               "test/events_test.cljs" "(ns app.events-test)"}
                              ["src" "test"])]
    (is (= [1 0] (mapv #(count (:unused-events %)) results))
        "unused registration appears once in its root")
    (is (= ["/work/src/events.cljs"] (->> results first :unused-events (mapv :file)))
        "unused registration retains source file")))

(deftest repeated-phantoms-reported-once-across-roots
  (let [files {"src/view.cljs" "(ns app.view) (dispatch [:missing]) (subscribe [:missing])"
               "test/view_test.cljs" "(ns app.view-test) (dispatch [:missing]) (subscribe [:missing])"}
        results (root-results re-frame/group files ["src" "test"])
        parent (root-results re-frame/group files [""])]
    (doseq [rule [:phantom-events :phantom-subs]]
      (is (= [0 1] (mapv #(count (rule %)) results))
          "repeated keyword has one representative across roots")
      (is (= (mapcat rule parent) (mapcat rule results))
          "split roots retain parent scan representative"))))

(deftest duplicate-registrations-across-roots
  (let [source "(ns app.events) (reg-event-db ::save (fn [db _] db)) (reg-sub ::total identity)"
        files {"src/events.cljs" source
               "test/events.cljs" source}
        results (root-results re-frame/group files ["src" "test"])]
    (doseq [rule [:duplicate-events :duplicate-subs]]
      (is (= [1 1] (mapv #(count (rule %)) results))
          "duplicate registration sites appear once in their roots"))
    (doseq [rule [:unused-events :unused-subs]]
      (is (= [0 1] (mapv #(count (rule %)) results))
          "unused keyword has one representative across roots"))))

(deftest registration-diagnostics-reported-once-across-roots
  (let [source "(ns app.events) (reg-event-fx ::save (fn [_ _] {})) (reg-sub ::total :=> first)"
        results (root-results re-frame/group
                              {"src/events.cljs" source
                               "test/events.cljs" source}
                              ["src" "test"])]
    (doseq [rule [:reg-event-fx-empty :reg-sub-=>-1-arity]]
      (is (= [0 1] (mapv #(count (rule %)) results))
          "keyword diagnostic has one representative across roots"))))

(deftest spade-call-across-roots
  (let [results (root-results spade/group
                              {"src/styles.cljs" "(ns app.styles) (defattrs button [] {:color :red})"
                               "test/styles_test.cljs"
                               "(ns app.styles-test (:require [app.styles :as styles])) (assoc (styles/button) :id :save)"}
                              ["src" "test"])]
    (is (= [[] []] (mapv #(vec (:unused-styles %)) results))
        "call in another root uses style")
    (is (= [1 0] (mapv #(count (:defattrs-as-data %)) results))
        "map use in another root reports declaration once")))

(deftest repeated-unused-style-reported-once-across-roots
  (let [source "(ns app.styles) (defclass button [] {:color :red})"
        results (root-results spade/group
                              {"src/styles.cljs" source
                               "test/styles.cljs" source}
                              ["src" "test"])]
    (is (= [0 1] (mapv #(count (:unused-styles %)) results))
        "unused style keyword has one representative across roots")))

(deftest reagent-sole-attr-use-across-roots
  (let [files {"src/styles.cljs" "(ns app.styles) (defclass button [] {:color :red})"
               "test/styles_test.cljs"
               "(ns app.styles-test (:require [app.styles :as styles])) [:button {:class (styles/button)}]"}
        results (root-results reagent/group files ["src" "test"])]
    (is (= [1 0] (mapv #(count (:defclass-as-sole-attr %)) results))
        "sole attr use in another root reports declaration once")))

(deftest reagent-other-use-across-roots
  (let [results (root-results reagent/group
                              {"src/styles.cljs"
                               "(ns app.styles) (defclass button [] {:color :red}) [:button {:class (button)}]"
                               "test/styles_test.cljs"
                               "(ns app.styles-test (:require [app.styles :as styles])) [:button {:class (styles/button) :id :save}]"}
                              ["src" "test"])]
    (is (= [[] []] (mapv :defclass-as-sole-attr results))
        "other props in another root prevent sole attr finding")))

(deftest idioms-function-definition-across-roots
  (let [results (root-results idioms/group
                              {"src/functions.cljs" "(ns app.functions) (defn f [x] x) (defn g [x] x) (defn h [x] x)"
                               "test/functions_test.cljs"
                               "(ns app.functions-test (:require [app.functions :as f])) (f/f (f/g (f/h xs)))"}
                              ["src" "test"])]
    (is (= [0 1] (mapv #(count (:nested-call-chain %)) results))
        "function definitions in another root settle call chain")))

(deftest root-order-keeps-parent-representatives
  (let [source "(ns app.same)
                (dispatch [:missing])
                (subscribe [:missing])
                (reg-event-fx ::save (fn [_ _] {}))
                (reg-sub ::total :=> first)
                (defclass button [] {:color :red})"
        files {"src/shared.cljs" source
               "test/shared.cljs" source}]
    (doseq [rule-group [re-frame/group spade/group]
            roots [["src" "test"] ["test" "src"]]]
      (let [parent (update-vals (first (root-results rule-group files [""])) frequencies)
            split (-> (apply merge-with into (root-results rule-group files roots)) (update-vals frequencies))]
        (is (= parent split)
            "root order retains parent finding sites and counts")))))

(deftest overlapping-roots-keep-per-root-findings
  (let [files {"src/app/events.cljs"
               "(ns app) (reg-event-db ::save (fn [db _] db)) (dispatch [::save])
                (defn log! [x] x) (reg-fx ::log log!)"}]
    (doseq [roots [["src" "src/app"] ["src/app" "src"] ["src" "src"]]]
      (let [results (root-results re-frame/group files roots)
            separate (mapv #(first (root-results re-frame/group files [%])) roots)]
        (is (= [[] []] (mapv :duplicate-events results))
            "overlapping files do not create duplicate registrations")
        (is (= [1 1] (mapv #(count (:reg-fx-public-fn %)) results))
            "shared file retains public fx finding in each root")
        (is (= separate results)
            "overlapping roots retain separate run finding sites and counts")))))

(deftest files-mode-keeps-phantom-in-changed-file
  (let [source "(ns app.view) (dispatch [:missing]) (subscribe [:missing])"
        files {"src/view.cljs" source
               "test/view_test.cljs" source}]
    (doseq [roots [["src" "test"] ["test" "src"] [""]]
            report-files [["/work/src/view.cljs"] ["/work/src/view.cljs" "/work/test/view_test.cljs"]]]
      (let [results (root-results re-frame/group files roots report-files)]
        (doseq [rule [:phantom-events :phantom-subs]]
          (is (= [(last report-files)] (->> results
                                            (mapcat rule)
                                            (mapv :file)))
              "phantom representative belongs to reportable files"))))))

(deftest files-mode-keeps-unused-style-in-changed-file
  (let [source "(ns app.styles) (defclass button [] {:color :red})"
        files {"src/styles.cljs" source
               "test/styles.cljs" source}]
    (doseq [roots [["src" "test"] ["test" "src"] [""]]]
      (let [results (root-results spade/group files roots ["/work/src/styles.cljs"])]
        (is (= ["/work/src/styles.cljs"] (->> results
                                              (mapcat :unused-styles)
                                              (mapv :file)))
            "unused style representative belongs to changed file")))))

(deftest files-mode-keeps-registration-diagnostics-in-changed-file
  (let [source "(ns app.events)
                (reg-sub ::total :=> first)
                (reg-event-fx ::db-only (fn [_ _] {:db {}}))
                (reg-event-fx ::empty-fx (fn [_ _] {}))
                (reg-event-db ::empty-db (fn [_ _] nil))
                (reg-event-db ::effects (fn [_ _] {:db {} :dispatch [:save]}))
                (defn log! [x] x) (reg-fx ::log log!)"
        files {"src/events.cljs" source
               "test/events.cljs" source}
        results (root-results re-frame/group files ["src" "test"] ["/work/src/events.cljs"])]
    (doseq [rule [:unused-subs :reg-sub-=>-1-arity :reg-event-fx-db-only
                  :reg-event-fx-empty :reg-event-db-empty :reg-event-db-returning-effects :reg-fx-public-fn]]
      (is (= ["/work/src/events.cljs"] (->> results
                                            (mapcat rule)
                                            (mapv :file)))
          "registration diagnostic representative belongs to changed file"))
    (is (= 4 (->> results
                  (mapcat :unused-events)
                  count))
        "unused event representatives belong to changed file")
    (is (every? #(= "/work/src/events.cljs" (:file %)) (mapcat :unused-events results))
        "unused events retain changed file sites")))

(deftest absolute-and-relative-roots-keep-per-root-findings
  (with-open [file-system (memory-fs/unix)]
    (memory-fs/write! (memory-fs/path file-system "/work/src/events.cljs")
                      "(ns app) (reg-event-db ::save (fn [db _] db)) (dispatch [::save])
                       (defn log! [x] x) (reg-fx ::log log!)")
    (doseq [roots [["src" "/work/src"] ["/work/src" "src"]]]
      (let [sources (mapv #(memory-fs/typed (memory-fs/path file-system %)) roots)
            together (binding [*err* (java.io.StringWriter.)] (core/run-all sources [re-frame/group]))
            separate (binding [*err* (java.io.StringWriter.)] (mapv #(core/run % [re-frame/group]) sources))]
        (is (= separate together)
            "absolute file identity preserves each root's finding paths")
        (is (= [1 1] (mapv #(count (get-in % [:group-results 0 :reg-fx-public-fn])) together))
            "relative and absolute roots retain shared fx finding")
        (is (= [[] []] (mapv #(get-in % [:group-results 0 :duplicate-events]) together))
            "relative and absolute paths contribute declarations once")))))

(deftest dot-segment-root-counts-each-file-once
  (with-open [file-system (memory-fs/unix)]
    (memory-fs/write! (memory-fs/path file-system "/work/src/events.cljs")
                      "(ns app) (reg-event-db :save (fn [db _] db))")
    (doseq [roots [["." "src"] ["/work/./src" "src"]]]
      (let [sources (mapv #(memory-fs/typed (memory-fs/path file-system %)) roots)
            results (binding [*err* (java.io.StringWriter.)] (core/run-all sources [re-frame/group]))]
        (is (= [[] []] (mapv #(get-in % [:group-results 0 :duplicate-events]) results))
            "dot segment spelling contributes declarations once")))))

(deftest mixed-root-spellings-keep-nested-representative
  (with-open [file-system (memory-fs/unix)]
    (memory-fs/write! (memory-fs/path file-system "/work/src/a.cljs") "(ns app.a) (dispatch [:missing])")
    (memory-fs/write! (memory-fs/path file-system "/work/src/z/b.cljs") "(ns app.z.b) (dispatch [:missing])")
    (doseq [rule-group [re-frame/group]
            roots [["src" "/work/src/z"] ["/work/src/z" "src"]]]
      (let [sources (mapv #(memory-fs/typed (memory-fs/path file-system %)) roots)
            together (binding [*err* (java.io.StringWriter.)] (core/run-all sources [rule-group]))]
        (is (= [1 1] (mapv #(count (get-in % [:group-results 0 :phantom-events])) together))
            "nested root keeps shared phantom whatever the path spelling")))))

(deftest mixed-root-spellings-keep-nested-unused-style
  (with-open [file-system (memory-fs/unix)]
    (memory-fs/write! (memory-fs/path file-system "/work/src/a.cljs") "(ns app.a) (defclass button [] {:color :red})")
    (memory-fs/write! (memory-fs/path file-system "/work/src/z/b.cljs") "(ns app.a) (defclass button [] {:color :red})")
    (doseq [roots [["src" "/work/src/z"] ["/work/src/z" "src"]]]
      (let [sources (mapv #(memory-fs/typed (memory-fs/path file-system %)) roots)
            together (binding [*err* (java.io.StringWriter.)] (core/run-all sources [spade/group]))]
        (is (every? seq (mapv #(get-in % [:group-results 0 :unused-styles]) together))
            "nested root keeps shared unused style whatever the path spelling")))))

(deftest main-creates-requested-timing-recorder
  (with-redefs [timings/recorder (fn [] (throw (ex-info "requested timing recorder" {})))
                core/run-all (fn [& _] (throw (ex-info "analysis without timings" {})))]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"^requested timing recorder$"
                          (core/-main "--timings" "--only" "re-frame" "test-projects/re-frame-spade-app/src"))
        "timings request creates recorder before analysis")))
