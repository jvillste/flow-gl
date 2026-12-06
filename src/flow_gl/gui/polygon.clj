(ns flow-gl.gui.polygon
  (:require [flow-gl.graphics.polygon :as graphics-polygon]
            [fungl.layouts :as layouts]))

(defn polygon-size [polygon _available-width _available-height]
  {:width (apply max (map :x (:points polygon)))
   :height (apply max (map :y (:points polygon)))})

(defn polygon [line-color fill-color line-width points]
  {:type :polygon
   :line-color line-color
   :line-width line-width
   :fill-color fill-color
   :points points
   :get-size polygon-size
   :draw-function graphics-polygon/draw
   :image-function-parameter-keys [:line-color :line-width :fill-color :points]
   :width (apply max (map :x points))
   :height (apply max (map :y points))})
