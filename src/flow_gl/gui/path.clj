(ns flow-gl.gui.path
  (:require [flow-gl.graphics.path :as graphics-path]
            [fungl.layouts :as layouts]))

(defn path-size [path _available-width _available-height]
  {:width (apply max (map :x (:points path)))
   :height (apply max (map :y (:points path)))})

(defn path [color line-width points]
  {:type :path
   :color color
   :line-width line-width
   :points points
   :draw-function graphics-path/draw
   :get-size path-size
   :image-function-parameter-keys [:color :line-width :points]
   :width (apply max (map :x points))
   :height (apply max (map :y points))})
