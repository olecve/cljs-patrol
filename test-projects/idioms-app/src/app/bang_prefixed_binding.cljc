(ns app.bang-prefixed-binding)

(defn shared [#?(:clj !server :cljs !client)]
  #?(:clj !server :cljs !client))
