(ns cljs-patrol.color
  (:require
   [clojure.string :as str]))

(def exact-hex #"(?i)#[0-9a-f]{3}(?:[0-9a-f]{5}|[0-9a-f]{3}|[0-9a-f])?")
(def function-pattern #"(?i)(?:rgba?|hsla?)\(")
(def ^:private exact-function (re-pattern (str function-pattern "[^()]+\\)")))

(defn normalize-hex [text]
  (let [lower (str/lower-case text)]
    (if (contains? #{4 5} (count lower))
      (str "#" (apply str (mapcat #(repeat 2 %) (subs lower 1))))
      lower)))

(defn normalized-literal
  "Return a comparable spelling when the whole string is a hex or functional color literal."
  [text]
  (cond
    (re-matches exact-hex text) (normalize-hex text)
    (re-matches exact-function text) (-> (str/lower-case text)
                                         (str/replace #"[\s,]+" ",")
                                         (str/replace #"\(,|,\)" #(if (= "(," %) "(" ")")))))

(defn rgb-channels
  "The red, green and blue values of a hex or `rgb`/`rgba` color, or nil for any other color.

  Alpha is dropped, so `#0026ff`, `#0026ff80` and `rgb(0, 38, 255)` give the same `[0 38 255]`."
  [text]
  (let [lower (str/lower-case text)]
    (if (re-matches exact-hex lower)
      (let [digits (subs (normalize-hex lower) 1)]
        (mapv #(Integer/parseInt (subs digits % (+ % 2)) 16) [0 2 4]))
      (when-let [[_ red green blue] (re-matches #"rgba?\(\s*(\d{1,3})[\s,]+(\d{1,3})[\s,]+(\d{1,3})\s*(?:[,/][^()]*)?\)" lower)]
        (mapv #(Integer/parseInt %) [red green blue])))))

(def ^:private embedded-color
  (re-pattern (str "(?i)#[0-9a-f]{3,8}(?![0-9a-z])|" function-pattern)))

(def ^:private color-declaration #"(?i)(?:^|[;{\s])(?:[a-z-]+-)?color\s*:")

(defn contains-color?
  "True when a string holds a hex or functional color, or a CSS color declaration, anywhere in it.

  Both `1px solid #0026ff` and `.card { color: blue }` hold one."
  [text]
  (some? (or (re-find embedded-color text) (re-find color-declaration text))))
