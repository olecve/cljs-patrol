(ns cljs-patrol.ns-imports-recovery-test
  (:require
   [cljs-patrol.groups.idioms :as idioms]
   [cljs-patrol.groups.tests :as tests]
   [cljs-patrol.parser :as parser]
   [cljs-patrol.temp-project :as project]
   [clojure.test :refer [deftest is]]
   [rewrite-clj.zip :as z]))

(defn- imports [source]
  (parser/find-ns-info (z/of-string source)))

(defn- idiom-count [source rule]
  (count (get-in (project/run-group (idioms/make-group nil true) {"app.clj" source}) [:results rule])))

(deftest vector-prefix-keeps-children-and-following-import
  (let [source "(ns app (:require [clojure [string :as s] [set :as st]] [clojure.core :as c]))"]
    (is (= {"s" "clojure.string"
            "st" "clojure.set"
            "c" "clojure.core"}
           (:aliases (imports source)))
        "vector prefix imports children and following library")
    (is (= 1 (idiom-count (str source " (vec (c/map f xs))") :vec-of-map-filter))
        "following alias still reaches idiom rule")))

(deftest vector-prefix-keeps-symbol-child
  (is (= [{:ns "clojure.set"
           :excludes #{}}]
         (:refer-alls (imports "(ns app (:use [clojure set]))")))
      "symbol child expands under vector prefix"))

(deftest set-exclusion-keeps-alias-and-excludes-names
  (let [source "(ns app (:require [clojure.string :as str :refer :all :exclude #{replace reverse}]))"
        info (imports source)]
    (is (= [{:ns "clojure.string"
             :excludes #{"replace" "reverse"}}] (:refer-alls info))
        "set members remain excluded from wildcard")
    (is (= 1 (idiom-count (str source " (first (sort (str/split text #\",\")))") :nested-call-chain))
        "set exclusion keeps string alias usable")))

(deftest set-only-selection-keeps-valid-neighbor
  (let [info (imports "(ns app (:use [clojure.string :as str :only #{join}])
  (:require [clojure.core :as c]))")]
    (is (= {"c" "clojure.core"} (:aliases info))
        "unsupported set selection leaves valid neighbor")
    (is (empty? (:refers info))
        "unsupported only set contributes no imports")))

(deftest set-refer-selection-keeps-valid-neighbor
  (let [info (imports "(ns app (:require [clojure.string :as str :refer #{join}] [clojure.core :as c]))")]
    (is (= {"c" "clojure.core"} (:aliases info))
        "unsupported refer set leaves valid neighbor")
    (is (empty? (:refers info))
        "unsupported refer set contributes no imports")))

(deftest list-exclusion-keeps-alias
  (is (= [{:ns "clojure.string"
           :excludes #{"replace"}}]
         (:refer-alls (imports "(ns app (:require [clojure.string :refer :all :exclude (replace)]))")))
      "list exclusion remains accepted"))

(deftest unreadable-libspec-keeps-valid-neighbors-and-analysis
  (let [source "(ns app (:require [clojure.string :as str] [broken :as b :refer [map] :rename {x}]
  [clojure.core :as c]))"
        info (imports source)]
    (is (= {"str" "clojure.string"
            "c" "clojure.core"}
           (:aliases info))
        "valid neighbors resolve without broken alias")
    (is (empty? (:refers info))
        "unreadable libspec contributes no selected names")
    (is (= 1 (idiom-count (str source " (c/cond ok 1 :else nil)") :cond-else-nil))
        "valid neighbor reaches file analysis")))

(deftest unreadable-vector-prefix-child-keeps-siblings
  (is (= {"str" "clojure.string"
          "c" "clojure.core"}
         (:aliases (imports "(ns app (:require [clojure [broken :rename {x}] [string :as str]]
  [clojure.core :as c]))")))
      "unreadable vector child leaves sibling and following imports"))

(deftest unreadable-list-prefix-child-keeps-siblings
  (is (= {"str" "clojure.string"
          "c" "clojure.core"}
         (:aliases (imports "(ns app (:require (clojure [broken :rename {x}] [string :as str])
  [clojure.core :as c]))")))
      "unreadable list child leaves sibling and following imports"))

(deftest invalid-prefix-child-keeps-valid-sibling
  (is (= {"str" "clojure.string"}
         (:aliases (imports "(ns app (:require [clojure [:broken :as b] [string :as str]]))")))
      "invalid prefix child leaves valid sibling"))

(deftest invalid-options-keep-other-clauses
  (let [info (imports "(ns app (:use [broken :as b :only [42]])
  (:use [clojure.string :only [join]]) (:require-macros [cljs.test :as t]))")]
    (is (= {"join" "clojure.string"} (:refers info))
        "invalid option leaves use imports")
    (is (= {"t" "cljs.test"} (:macro-aliases info))
        "invalid option leaves macro imports")))

(deftest unreadable-namespace-attributes-keep-imports
  (is (= {"c" "clojure.core"}
         (:aliases (imports "(ns app {:broken {x}} (:require [clojure.core :as c]))")))
      "unreadable attributes do not erase imports"))

(deftest unreadable-unrelated-clause-keeps-imports
  (is (= {"c" "clojure.core"}
         (:aliases (imports "(ns app (:import {x}) (:require [clojure.core :as c]))")))
      "unreadable nonrequire clause leaves imports"))

(deftest unreadable-clause-head-keeps-following-clause
  (is (= {"c" "clojure.core"}
         (:aliases (imports "(ns app ({x} [broken :as b]) (:require [clojure.core :as c]))")))
      "unreadable clause head leaves following imports"))

(deftest malformed-clj-splice-keeps-file-analysis
  (is (= 1 (count (get-in (project/run-group (tests/make-group nil true)
                                             {"app.cljc" "(ns app) (require #?@(:clj 1)) (is true \"message\")"})
                          [:results :assertion-message-inline])))
      "malformed clj splice keeps assertion finding"))

(deftest malformed-cljs-splice-keeps-projected-analysis
  (is (= 1 (count (get-in (project/run-group tests/group
                                             {"app.cljc" "(ns app) (require #?@(:cljs 1)) (is true \"message\")"})
                          [:results :assertion-message-inline])))
      "malformed cljs splice keeps assertion finding"))

(deftest malformed-splice-import-keeps-neighbor-unresolved
  (let [info (imports "(ns app (:require [broken :as b #?@(:clj 1 :cljs 1)] [clojure.core :as c]))")]
    (is (= {"c" "clojure.core"}
           (:aliases info))
        "malformed splice libspec stays unresolved beside valid import")
    (is (= {"c" "clojure.core"} (get-in info [:platform-ns-info :clj :aliases]))
        "clj imports survive malformed splice")
    (is (= :all (:shadowed-core info))
        "malformed splice keeps core resolution conservative")))

(deftest malformed-conditional-body-keeps-valid-conditional-import
  (let [info (imports "(ns app (:require #?(:clj [clojure.core :as c] :cljs [cljs.core :as c])))
  (require #?@1)")]
    (is (= {"c" "cljs.core"}
           (:aliases info))
        "malformed conditional body leaves cljs imports")
    (is (= {"c" "clojure.core"} (get-in info [:platform-ns-info :clj :aliases]))
        "malformed conditional body leaves clj imports")))

(deftest clj-projection-preserves-malformed-splice-and-projects-sibling
  (is (= "(require #?@(:clj 1)) 2"
         (z/root-string (parser/clj-view (z/of-string "(require #?@(:clj 1)) #?(:clj 2 :cljs 3)"))))
      "malformed splice stays written while sibling projects"))

(deftest cljs-projection-preserves-malformed-splice-and-projects-sibling
  (is (= "(require #?@(:cljs 1)) 3"
         (z/root-string (parser/cljs-view (z/of-string "(require #?@(:cljs 1)) #?(:clj 2 :cljs 3)"))))
      "malformed splice stays written while cljs sibling projects"))

(deftest metadata-vector-prefix-keeps-imports
  (is (= {"s" "clojure.string"}
         (:aliases (imports "(ns app (:require ^:first ^:second [clojure [string :as s]]))")))
      "metadata on vector prefix leaves imports"))

(deftest metadata-list-prefix-keeps-imports
  (is (= {"s" "clojure.string"}
         (:aliases (imports "(ns app (:require ^:first ^:second (clojure [string :as s])))")))
      "metadata on list prefix leaves imports"))

(deftest metadata-require-clause-keeps-imports
  (is (= {"s" "clojure.string"}
         (:aliases (imports "(ns app ^:first ^:second (:require [clojure.string :as s]))")))
      "metadata on require clause leaves imports"))

(deftest unreadable-namespace-name-metadata-keeps-imports
  (is (= {"s" "clojure.string"}
         (:aliases (imports "(ns ^{:bad {x}} app (:require [clojure.string :as s]))")))
      "unreadable metadata leaves valid namespace name and imports"))

(deftest ignored-set-only-keeps-require-alias
  (let [info (imports "(ns app (:require [clojure.string :as str :only #{join}]))")]
    (is (= {"str" "clojure.string"} (:aliases info))
        "only option without use or refer stays ignored")
    (is (empty? (:refers info))
        "ignored only set selects no names")))

(deftest refer-all-ignores-only-set
  (is (= [{:ns "clojure.string"
           :excludes #{}}]
         (:refer-alls (imports "(ns app (:use [clojure.string :refer :all :only #{join}]))")))
      "explicit refer all overrides only set"))

(deftest use-refer-selection-overrides-only
  (is (= {"join" "clojure.string"}
         (:refers (imports "(ns app (:use [clojure.string :refer [join] :only [split]]))")))
      "explicit refer selection overrides only names"))

(deftest only-all-keeps-valid-neighbor
  (let [info (imports "(ns app (:use [broken :as b :only :all]) (:require [clojure.core :as c]))")]
    (is (= {"c" "clojure.core"} (:aliases info))
        "unsupported only all leaves valid alias")
    (is (empty? (:refer-alls info))
        "unsupported only all contributes no wildcard")))

(deftest empty-prefix-keeps-valid-neighbor
  (let [info (imports "(ns app (:require (clojure) [clojure.core :as c]))")]
    (is (= {"c" "clojure.core"} (:aliases info))
        "empty prefix leaves valid neighbor")
    (is (= :all (:shadowed-core info))
        "empty prefix keeps core imports uncertain")))

(deftest empty-set-exclusion-keeps-import
  (is (= [{:ns "clojure.string"
           :excludes #{}}]
         (:refer-alls (imports "(ns app (:require [clojure.string :refer :all :exclude #{}]))")))
      "empty set exclusion keeps wildcard import"))

(deftest invalid-set-exclusion-keeps-valid-neighbor
  (let [info (imports "(ns app (:require [broken :as b :exclude #{join :split}] [clojure.core :as c]))")]
    (is (= {"c" "clojure.core"} (:aliases info))
        "invalid set member leaves valid neighbor")
    (is (= :all (:shadowed-core info))
        "invalid set member keeps core names uncertain")))
