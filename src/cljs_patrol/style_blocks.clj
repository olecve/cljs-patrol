(ns cljs-patrol.style-blocks
  "Shared reading of Spade defclass/defattrs bodies.
  A declaration holds one base style map plus nested selector vectors, each carrying a selector
  and a style map of its own, to any depth. Every rule over style declarations needs the same two
  views of that shape — the maps, and the selectors above them — so they are read in one place."
  (:require
   [cljs-patrol.parser :as parser]
   [clojure.string :as str]
   [rewrite-clj.zip :as z]))

(def style-decl-fns #{"defclass" "defattrs"})

(defn style-decl? [list-loc]
  (contains? style-decl-fns (parser/sym-name (z/down list-loc))))

(defn map-key-locs [map-loc]
  (take-nth 2 (parser/child-locs map-loc)))

(defn selector-head
  "Zlocs of a nested selector vector up to its style map.
  Garden reads those as the selector; the map and anything after it is the body."
  [vector-loc]
  (->> vector-loc
       parser/child-locs
       (take-while #(not= :map (z/tag %)))))

(defn selector-label [vector-loc]
  (->> vector-loc selector-head (map parser/raw) (str/join " ")))

(defn selector-path-label
  "Read one level of a selector path, stopping before a child block even when the parent has no map."
  [block]
  (->> block
       selector-head
       (take-while #(not (contains? #{:vector :namespaced-map :meta} (z/tag %))))
       (remove #(= :uneval (z/tag %)))
       (map parser/raw)
       (str/join " ")))

(defn selector-path
  "Return selector heads above a style map, without child blocks or their values."
  [map-loc]
  (->> (iterate z/up (z/up map-loc))
       (take-while #(= :vector (some-> % z/tag)))
       reverse
       (mapv selector-path-label)))

(defn selector-block?
  "True when the vector carries a style map of its own.
  That is what separates a selector block from one of Garden's value vectors, such as the
  `[[0 :auto]]` in `{:margin [[0 :auto]]}`."
  [vector-loc]
  (boolean (some #(= :map (z/tag %)) (parser/child-locs vector-loc))))

(defn nested-vectors
  "Every vector under `loc`, depth-first, without descending into style maps."
  [loc]
  (->> loc
       parser/child-locs
       (mapcat (fn [child]
                 (case (z/tag child)
                   :map nil
                   :vector (cons child (nested-vectors child))
                   (nested-vectors child))))))

(defn selector-blocks [loc]
  (->> loc
       nested-vectors
       (filter selector-block?)))

(defn style-maps
  "Every map literal Spade reads as a style body, tagged with the selector path above it.

  The base map's path is the empty string. Only literals nested directly in the declaration or
  in a selector vector are collected — a map a call produces, `(merge …)` or `(case …)`, is not
  something this can read."
  ([loc] (style-maps loc ""))
  ([loc selector]
   (->> loc
        parser/child-locs
        (mapcat (fn [child]
                  (case (z/tag child)
                    :map [{:map-loc child
                           :selector selector}]
                    :vector (style-maps child (str/trim (str selector " " (selector-label child))))
                    nil))))))
