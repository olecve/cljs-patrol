(ns cljs-patrol.groups.comments-test
  (:require
   [cljs-patrol.group :as group]
   [cljs-patrol.groups.comments :as comments]
   [cljs-patrol.severity :as severity]
   [cljs-patrol.temp-project :as temp-project]
   [clojure.string :as str]
   [clojure.test :refer [deftest is]]))

(defn- findings-in [source]
  (->> (temp-project/run-group comments/group {"app/core.cljs" source})
       :results
       :commented-out-code
       (mapv (juxt :row :form))))

(defn- commented-out-code
  "Analyze `lines` after an ns form requiring `api` and `rf`, and return the [row form] of each finding."
  [lines]
  (->> lines
       (cons "(ns app.core (:require [api.core :as api] [re-frame.core :as rf]))")
       (str/join "\n")
       findings-in))

(defn- separate [comments] (interpose "" comments))

(deftest code-in-comment-is-flagged
  (is (= [[3 "(rf/dispatch [::load id])"]
          [4 "(js/console.log \"debug\" x) [:span (tr :title)]"]
          [7 "(defn old-view [] [:div \"old\"])"]
          [11 "(when (open? x) [modal {:on-close close}])"]]
         (commented-out-code ["(defn view []"
                              "  ;; (rf/dispatch [::load id])"
                              "   ;(js/console.log \"debug\" x)"
                              "   ;; [:span (tr :title)]"
                              "  [:div])"
                              ";; (defn old-view []"
                              ";;   [:div \"old\"])"
                              ""
                              "(def x"
                              "  ;; (when (open? x)"
                              "  ;;   [modal {:on-close close}])"
                              "  1)"]))
      "reads block of lines at one column holding code call"))

(deftest each-code-signal-is-read
  (is (= [[2 "(swap! state f)"]
          [4 "(when (nil? x) (render))"]
          [6 "(-> x (render))"]
          [8 "(= 3 x)"]
          [10 "(let [x 1] (render x))"]
          [12 "(api/save x)"]
          [14 "(js/alert x)"]
          [16 "(map #(render %) xs)"]
          [18 "(matches #\"x\" s)"]
          [20 "(render ::x)"]]
         (commented-out-code (separate [";; (swap! state f)"
                                        ";; (when (nil? x) (render))"
                                        ";; (-> x (render))"
                                        ";; (= 3 x)"
                                        ";; (let [x 1] (render x))"
                                        ";; (api/save x)"
                                        ";; (js/alert x)"
                                        ";; (map #(render %) xs)"
                                        ";; (matches #\"x\" s)"
                                        ";; (render ::x)"])))
      "bang or predicate head with arguments, operator head, code head, alias call, fn literal, regex, auto-resolved keyword"))

(deftest finding-points-at-first-form-of-block
  (is (= [[3 "(prn (x))"]]
         (commented-out-code [";; ;; Prose kept from an older comment"
                              ";; (prn (x))"]))
      "skips leading line that is itself comment"))

(deftest blocks-opening-alike-stay-apart
  (is (= [[2 "(bench [] (render! x))"] [4 "(bench [] (render! y))"]]
         (commented-out-code [";; (bench [] (render! x))"
                              ""
                              ";; (bench [] (render! y))"]))
      "keeps whole block as form"))

(deftest prose-in-parentheses-is-left-alone
  (is (empty? (commented-out-code (separate [";; (returns (nil) when empty)"
                                             ";; (deprecated (use new-fn))"
                                             ";; (calls rf/dispatch twice)"
                                             ";; (wraps js/setTimeout)"
                                             ";; (read/write (access))"
                                             ";; (yes/no)"
                                             ";; (follow-up (later))"
                                             ";; (built-in {:x 1})"
                                             ";; (default 300)"
                                             ";; (only :app/dev)"
                                             ";; (unknown/alias x)"
                                             ";; (should we cache this?)"
                                             ";; (works for now!)"
                                             ";; (hack!)"
                                             ";; (draft -> review -> done)"
                                             ";; (n > 0)"
                                             ";; (calls `save` twice)"
                                             ";; (it's 'quoted' text)"
                                             ";; (cc @bob)"
                                             ";; (render @state)"
                                             ";; (render #{x})"
                                             ";; (api/first ,,,)"
                                             ";; (use let here (later))"
                                             ";; (try (again))"
                                             ";; [root]"
                                             ";; (child [leaf])"])))
      "nested form, slash pair, unknown alias, or qualified symbol off call head"))

(deftest each-strict-reading-condition-leaves-prose-alone
  (is (empty? (commented-out-code (separate [";; then call (save! x)"
                                             ";; [:div @x]"
                                             ";; (1 @x)"
                                             ";; [:dispatch [::kw args...]]"
                                             ";; (save! … x)"
                                             ";; {:ms N :dispatch (swap! x)}"
                                             ";; (swap! x) ;=> 2"
                                             ";; (see (swap! x))"
                                             ";; (e.g (swap! x))"
                                             ";; (cf. (swap! x))"
                                             ";; (RFC 7231 (swap! x))"
                                             ";; (unbalanced (swap! x)"
                                             "(defn f [x] (inc x)) ; (swap! x f)"])))
      "word outside form, no call, placeholder, REPL result, prose word, capital, unparsable, or trailing"))

(deftest example-a-comment-introduces-is-left-alone
  (is (empty? (commented-out-code [";; Example:"
                                   ""
                                   ";;   (swap! state f)"]))
      "skips example after comment ending in colon")
  (is (= [[5 "(swap! state f)"]]
         (commented-out-code [";; Steps:"
                              ""
                              ""
                              ";; (swap! state f)"]))
      "reads code further from colon"))

(deftest comment-opening-file-is-read
  (is (= [[1 "(prn (x))"]]
         (findings-in ";; (prn (x))\n(ns app.core)"))
      "reads comment nothing precedes"))

(deftest repl-code-in-comment-form-is-left-alone
  (is (empty? (commented-out-code ["(comment"
                                   "  ;; (reset! state {:x 1})"
                                   "  (prn 1))"]))
      "comment form holds REPL code on purpose"))

(defn- findings-for [rule lines]
  (let [source (str/join "\n" (cons "(ns app.core (:require [permissions :as p]))" lines))]
    (get (:results (temp-project/run-group comments/group {"app/core.cljs" source})) rule)))

(defn- restating [lines]
  (->> (findings-for :restating-comment lines) (mapv (juxt :row :form))))

(deftest comment-saying-next-line-is-flagged
  (is (= [[3 ";; Create a project project (post-project {:title \"x\"})"]
          [5 ";; Fetch tagged documents (fetch-tagged documents)"]
          [7 ";; sort by count and text (sort-by (juxt count text) rows)"]
          [9 ";; Gets the users (get-users db)])"]]
         (restating ["(let ["
                     "  ;; Create a project"
                     "  project (post-project {:title \"x\"})"
                     "  ;; Fetch tagged documents"
                     "  (fetch-tagged documents)"
                     "  ;; sort by count and text"
                     "  (sort-by (juxt count text) rows)"
                     "  ;; Gets the users"
                     "  (get-users db)])"]))
      "action verb, every other word on next line, plurals and verb forms folded"))

(defn- step [comment-line next-line] (str "(def x\n  " comment-line "\n  " next-line ")"))

(deftest comment-adding-to-next-line-is-left-alone
  (is (empty? (restating (separate [(step ";; Create a project for the owner" "(post-project {})")
                                    (step ";; Personal settings" "(settings :personal)")
                                    (step ";; Fetch documents because cache is stale" "(fetch-documents)")
                                    (step ";; Fetch documents (tagged)" "(fetch-documents)")
                                    (step ";; Fetch: documents" "(fetch-documents)")
                                    (step ";; Fetch the documents and then fetch project documents" "(fetch-project-documents)")
                                    (step ";; Fetch the" "(fetch-documents)")
                                    (step ";; Fetch documents" ";; tagged by the user\n  (fetch-documents)")
                                    (step ";; Fetch documents" "\n  (fetch-documents)")
                                    "(fetch-documents) ; Fetch documents"])))
      "word next line lacks, no action verb, reason, punctuation, over six words, nothing named, block, blank or trailing"))

(deftest comment-in-block-is-left-alone
  (is (empty? (restating ["(def x"
                          "  ;; Fetch documents"
                          "  ;; fetch-documents"
                          "  (fetch-documents))"]))
      "reads one-line block only"))

(deftest label-above-definition-or-entry-is-left-alone
  (is (empty? (restating (separate [";; Filter panel\n(defn filter-panel [] [:div])"
                                    ";; Add tag drawer\n(defn- add-tag-drawer [] [:div])"
                                    ";; Update handlers\n(rf/reg-event-fx ::update-handler (fn [_ _] {}))"
                                    ";; Set of colors\n(def set-of-colors #{})"
                                    "(def routes\n  [;; Export settings\n   [\"/export\" :settings/export]])"
                                    "(def pages\n  {;; Personal settings\n   :settings/personal [personal-settings]})"
                                    "(def routes\n  [;; Export settings\n   [\"/export\" export-settings]])"
                                    "(def pages\n  {;; Export settings\n   :settings/export export-settings})"
                                    ";; Update handlers\n(rf/reg-event-fx :update update-handler)"
                                    ";; Update handlers\n(reg-sub :update update-handler)"])))
      "reads comment above definition, route or map entry as label"))

(deftest words-only-in-strings-or-keywords-are-left-alone
  (is (empty? (restating (separate [(step ";; Duplicate the collection" "duplicate-title \"Duplicated Collection\"")
                                    (step ";; Sort by date" "(sort-by (comp :date-time first) rows)")])))
      "matches symbols only"))

(deftest comment-on-last-line-is-left-alone
  (is (empty? (findings-in "(ns app.core)\n;; Fetch documents"))
      "reads no next line past end of file"))

(deftest crlf-line-endings-keep-rows
  (is (= [[3 ";; Create a project (create-project db))"]]
         (->> (temp-project/run-group comments/group {"app/core.cljs" "(ns app.core)\r\n(def x\r\n  ;; Create a project\r\n  (create-project db))"})
              :results
              :restating-comment
              (mapv (juxt :row :form))))
      "maps comment to its next line"))

(deftest comment-without-words-is-left-alone
  (is (empty? (restating (separate [(step ";;" "(fetch-documents)")
                                    (step ";; ---" "(fetch-documents)")
                                    (step ";; …" "(fetch-documents)")])))
      "reads empty or punctuation-only comment without crashing"))

(deftest comment-above-comment-is-left-alone
  (is (empty? (restating ["(def x"
                          "  ;; Fetch documents"
                          "    ; fetch-documents"
                          "  1)"]))
      "reads no comment as next line"))

(deftest plural-with-es-folds-onto-singular
  (is (= [[3 ";; Find matches (find-match db))"]]
         (restating ["(def x"
                     "  ;; Find matches"
                     "  (find-match db))"]))
      "folds es plural"))

(defn- bare-see-pointers [lines]
  (->> (findings-for :bare-see-pointer lines) (mapv (juxt :row :col :form))))

(deftest qualified-pointer-reports-comment-position-and-head
  (is (= [[3 3 ";; See `permissions/editor?`. permissions/editor?"]]
         (bare-see-pointers ["(defn can-edit? [user doc]"
                             "  ;; See `permissions/editor?`."
                             "  (permissions/editor? user doc))"]))))

(deftest lowercase-see-reports-pointer
  (is (= [[3 3 ";; see `editor?`. editor?"]]
         (bare-see-pointers ["(defn f []" "  ;; see `editor?`." "  (editor?))"]))))

(deftest unquoted-symbol-reports-pointer
  (is (= [[3 3 ";; See permissions/editor? permissions/editor?"]]
         (bare-see-pointers ["(defn f []" "  ;; See permissions/editor?" "  (permissions/editor?))"]))))

(deftest unquoted-symbol-with-period-reports-pointer
  (is (= [[3 3 ";; See editor?. editor?"]]
         (bare-see-pointers ["(defn f []" "  ;; See editor?." "  (editor?))"]))))

(deftest constructor-symbol-keeps-trailing-dot
  (is (= [[3 3 ";; See String. String."]]
         (bare-see-pointers ["(defn f []" "  ;; See String." "  (String.))"]))))

(deftest pointer-with-explanation-is-left-alone
  (is (= [] (bare-see-pointers [";; See `permissions/editor?` for who counts as an editor."
                                "(def edit-roles #{:owner :editor})"
                                "(permissions/editor?)"]))))

(deftest different-call-head-is-left-alone
  (is (= [] (bare-see-pointers ["(defn f []" "  ;; See `other/thing`." "  (permissions/editor? 1 2))"]))))

(deftest nested-call-starting-on-ninth-line-is-left-alone
  (is (= [] (bare-see-pointers ["(defn g []" "  ;; See `x/y`"
                                "  (when ready?" "" "" "" "" "" "" ""
                                "    (" "     x/y)))"]))))

(deftest nested-call-starting-on-eighth-line-reports-pointer
  (is (= [[3 3 ";; See `x/y` x/y"]]
         (bare-see-pointers ["(defn g []" "  ;; See `x/y`"
                             "  (when ready?" "" "" "" "" "" ""
                             "    (" "     x/y)))"]))))

(deftest call-above-pointer-is-left-alone
  (is (= [] (bare-see-pointers ["(defn h [] (x/y))" ";; See `x/y`." "(def z 1)"]))))

(deftest symbol-in-vector-is-left-alone
  (is (= [] (bare-see-pointers ["(defn k [a]" "  ;; See `x/y`." "  [x/y a])"]))))

(deftest trailing-pointer-is-left-alone
  (is (= [] (bare-see-pointers ["(defn k []" "  (prepare) ;; See x/y" "  (x/y))"]))))

(deftest pointer-after-opening-delimiter-is-left-alone
  (is (= [] (bare-see-pointers ["(def k [ ;; See x/y" "        (x/y)])"]))))

(deftest pointer-in-docstring-is-left-alone
  (is (= [] (bare-see-pointers ["(defn k" "  \"First line." "  ;; See x/y" "  \"" "  [] (x/y))"]))))

(deftest call-outside-enclosing-form-is-left-alone
  (is (= [] (bare-see-pointers ["(defn k []" "  (when ready?" "    ;; See x/y" "    (prepare)) (x/y))"]))))

(deftest pointer-using-another-alias-is-left-alone
  (is (= [] (bare-see-pointers ["(defn f []" "  ;; See permissions/editor?" "  (p/editor?))"]))))

(deftest symbol-with-different-case-is-left-alone
  (is (= [] (bare-see-pointers ["(defn f []" "  ;; SEE X/Y" "  (x/y))"]))))

(deftest continued-explanation-is-left-alone
  (is (= [] (bare-see-pointers ["(defn f []" "  ;; See x/y" "  ;; for the full policy." "  (x/y))"]))))

(deftest pointer-split-across-block-reports-first-row
  (is (= [[3 3 ";; See x/y x/y"]]
         (bare-see-pointers ["(defn f []" "  ;;  See" "  ;;  x/y  " "  (x/y))"]))))

(deftest quoted-list-is-left-alone
  (is (= [] (bare-see-pointers ["(defn f []" "  ;; See x/y" "  '(x/y))"]))))

(deftest discarded-call-is-left-alone
  (is (= [] (bare-see-pointers ["(defn f []" "  ;; See x/y" "  #_(x/y) nil)"]))))

(deftest bare-see-pointer-defaults-to-off
  (is (= :off (-> comments/group group/default-levels :bare-see-pointer))))

(deftest qualified-rule-key-enables-bare-see-pointer
  (is (= :warning (-> (severity/policy [comments/group] {:rules {:comments/bare-see-pointer :warning}} {} false)
                      :levels
                      :bare-see-pointer))))

(deftest top-level-pointer-reports-next-form-call
  (is (= [[2 1 ";; See x/y x/y"]] (bare-see-pointers [";; See x/y" "(x/y 1)"]))))

(deftest top-level-pointer-ignores-later-form-call
  (is (= [] (bare-see-pointers [";; See x/date" "(def pattern \"y\")" "" "(defn show [d] (x/date d))"]))))

(deftest pointer-above-fn-literal-reports-pointer
  (is (= [[3 3 ";; See foo foo"]] (bare-see-pointers ["(def handler" "  ;; See foo" "  #(foo %))"]))))

(deftest code-after-opening-bracket-reports-commented-out-code
  (is (= 1 (count (commented-out-code ["(def handlers" "  [;; (x/dispatch [::load id])" "   other])"])))))

(deftest pointer-block-starting-after-opening-delimiter-is-left-alone
  (is (= [] (bare-see-pointers ["(def k [;; See" "        ;; x/y" "        (x/y)])"]))))

(deftest pointer-above-do-step-ignores-later-step
  (is (= [] (bare-see-pointers ["(defn run [x]" "  (do" "    ;; See check" "    (step-one x)" "    (check x)))"]))))

(deftest pointer-above-cond-branch-ignores-later-branch
  (is (= [] (bare-see-pointers ["(defn run [x]"
                                "  (cond"
                                "    ;; See validate"
                                "    (a? x) (handle x)"
                                "    :else (validate x)))"]))))

(deftest pointer-above-let-binding-ignores-later-binding
  (is (= [] (bare-see-pointers ["(defn run [a]" "  (let [x 1" "        ;; See foo" "        b (bar a)" "        c (foo b)]" "    c))"]))))

(deftest pointer-above-let-binding-is-left-alone
  (is (= [] (bare-see-pointers ["(defn run [a]" "  (let [x 1" "        ;; See foo" "        b (foo a)]" "    b))"]))))

(deftest pointer-above-map-entry-is-left-alone
  (is (= [] (bare-see-pointers ["(def config" "  {:a 1" "   ;; See foo" "   :b (foo)})"]))))

(deftest pointer-above-map-entry-ignores-later-entry
  (is (= [] (bare-see-pointers ["(def config" "  {:z 1" "   ;; See foo" "   :a \"x\"" "   :b (foo)})"]))))

(deftest pointer-above-threaded-symbol-ignores-later-step
  (is (= [] (bare-see-pointers ["(defn run [items]" "  (->> items" "       ;; See normalize" "       sort-items" "       (normalize)))"]))))

(deftest top-level-pointer-above-symbol-ignores-later-form
  (is (= [] (bare-see-pointers [";; See helper" "some-var" "(helper 1)"]))))

(deftest pointer-continuing-trailing-comment-is-left-alone
  (is (= [] (bare-see-pointers ["(defn k []" "  (prepare) ;; trailing note" "            ;; See helper" "  (helper))"]))))

(deftest pointer-below-own-line-comment-after-blank-line-reports-pointer
  (is (= [[5 3 ";; See helper helper"]]
         (bare-see-pointers ["(defn k []" "  (prepare) ;; trailing note" "" "  ;; See helper" "  (helper))"]))))

(deftest split-pointer-continuing-trailing-comment-is-left-alone
  (is (= [] (bare-see-pointers ["(defn k []" "  (prepare) ;; trailing note" "            ;; See" "            ;; helper" "  (helper))"]))))

(deftest pointer-before-blank-line-is-left-alone
  (is (= [] (bare-see-pointers [";; See helper" "" "(defn k [x] (prepare x) (helper x))"]))))

(deftest pointer-before-another-comment-is-left-alone
  (is (= [] (bare-see-pointers ["(defn k []" "  ;; See helper" "    ;; TODO tidy" "  (helper))"]))))

(deftest pointer-above-reader-conditional-is-left-alone
  (is (= [] (bare-see-pointers ["(defn k []" "  ;; See helper" "  #?(:clj (other) :cljs (helper)))"]))))

(deftest pointer-under-trailing-comment-at-other-column-reports-pointer
  (is (= [[4 3 ";; See helper helper"]]
         (bare-see-pointers ["(defn k []" "  (prepare x) ;; trailing" "  ;; See helper" "  (helper x))"]))))
