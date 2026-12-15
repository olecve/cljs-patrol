(ns app.core
  (:require [spade.core :refer [defclass]]
            [app.tokens :as tokens]))

(defclass whisper-tone []
  {:opacity 0.5})

(defclass tile-tone []
  [:section [:a {:opacity tokens/border-2 :color :red}]])
