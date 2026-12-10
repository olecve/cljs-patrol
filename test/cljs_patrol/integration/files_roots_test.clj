(ns cljs-patrol.integration.files-roots-test
  "Runs the CLI in a JVM of its own, from a project folder, to check --files against roots spelled with a dot."
  (:require
   [cljs-patrol.temp-dir :as temp-dir]
   [clojure.java.io :as io]
   [clojure.java.shell :refer [sh]]
   [clojure.string :as str]
   [clojure.test :refer [deftest is]]))

(defn- write! [dir file text]
  (let [f (io/file dir file)]
    (io/make-parents f)
    (spit f text)))

(defn- absolute-class-path []
  (str/join java.io.File/pathSeparator (map
                                        #(.getAbsolutePath (io/file %))
                                        (str/split (System/getProperty
                                                    "java.class.path") (re-pattern java.io.File/pathSeparator)))))

(deftest files-mode-keeps-finding-with-dot-root
  (temp-dir/with-dir
    "files-roots"
    (fn [dir]
      (write! dir "src/a.cljs" "(ns app) (dispatch [:missing])")
      (write! dir "test/z.cljs" "(ns app) (dispatch [:missing])")
      (let [{:keys [out]} (sh "java" "-cp" (absolute-class-path) "clojure.main" "-m" "cljs-patrol.core"
                              "--only" "re-frame" "--files" "src/a.cljs,test/z.cljs" "." "src"
                              :dir dir)]
        (is (str/includes? out ":missing")
            "phantom dispatch stays reported when roots overlap through a dot")))))
