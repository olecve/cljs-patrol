(ns cljs-patrol.color-test
  (:require
   [cljs-patrol.color :as color]
   [clojure.test :refer [deftest is]]))

(deftest rgb-channels-reads-short-hex
  (is (= [255 0 51] (color/rgb-channels "#F03"))))

(deftest rgb-channels-reads-long-hex-and-drops-alpha
  (is (= [0 38 255] (color/rgb-channels "#0026ff80"))))

(deftest rgb-channels-reads-comma-rgb
  (is (= [0 38 255] (color/rgb-channels "rgb(0, 38, 255)"))))

(deftest rgb-channels-reads-space-rgba-and-drops-alpha
  (is (= [0 38 255] (color/rgb-channels "RGBA(0 38 255 / 0.5)"))))

(deftest rgb-channels-leaves-hsl-unread
  (is (nil? (color/rgb-channels "hsl(36, 91%, 55%)"))))

(deftest rgb-channels-leaves-percent-rgb-unread
  (is (nil? (color/rgb-channels "rgb(0%, 15%, 100%)"))))

(deftest normalized-literal-writes-space-syntax-with-commas
  (is (= "rgb(0,38,255)" (color/normalized-literal "RGB( 0 38  255 )"))))

(deftest normalized-literal-keeps-channels-apart
  (is (not= (color/normalized-literal "rgb(1 23 4)") (color/normalized-literal "rgb(12 3 4)"))))

(deftest contains-color-finds-hex-in-shorthand
  (is (color/contains-color? "1px solid #0026ff")))

(deftest contains-color-finds-function-in-shorthand
  (is (color/contains-color? "0 0 4px rgba(0, 0, 0, 0.2)")))

(deftest contains-color-leaves-anchor-alone
  (is (not (color/contains-color? "/docs#section-2"))))

(deftest contains-color-leaves-word-after-hash-alone
  (is (not (color/contains-color? "#deadline"))))

(deftest contains-color-finds-named-color-declaration
  (is (color/contains-color? ".card { background-color: blue }")))

(deftest contains-color-leaves-color-word-alone
  (is (not (color/contains-color? "watercolor: a technique"))))
