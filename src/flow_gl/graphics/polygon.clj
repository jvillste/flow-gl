(ns flow-gl.graphics.polygon
  (:require
   [fungl.color :as color])
  (:import
   (java.awt BasicStroke Color)
   (java.awt.geom GeneralPath)))

(defn- create-closed-path [points]
  (let [general-path (GeneralPath. GeneralPath/WIND_EVEN_ODD (count points))
        first-point (first points)]

    (.moveTo general-path
             (double (:x first-point))
             (double (:y first-point)))

    (doseq [point (rest points)]
      (.lineTo general-path (double (:x point)) (double (:y point))))

    (.closePath general-path)

    general-path))

(defn- set-color [graphics color]
  (let [[r g b a] (color/convert-color-channel-values-to-floats (color/add-alpha color 1.0))]
    (.setColor graphics (Color. r g b a))))

(defn draw
  "Draws a closed polygon through points. When fill-color is given, the
  polygon is filled with it. A line-width of zero draws no outline."
  ([graphics line-color line-width points]
   (draw graphics line-color line-width nil points))

  ([graphics line-color line-width fill-color points]
   (when (seq points)
     (let [closed-path (create-closed-path points)]
       (when fill-color
         (set-color graphics fill-color)
         (.fill graphics closed-path))

       (when (pos? line-width)
         (set-color graphics line-color)
         (.setStroke graphics (BasicStroke. line-width))
         (.draw graphics closed-path))))))
