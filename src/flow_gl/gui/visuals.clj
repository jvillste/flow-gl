(ns flow-gl.gui.visuals
  (:require
   [clojure.java.io :as io]
   [clojure.test :refer :all]
   [flow-gl.graphics.buffered-image :as buffered-image]
   [flow-gl.graphics.font :as font]
   [flow-gl.graphics.rectangle :as rectangle]
   [flow-gl.graphics.text :as text]
   [flow-gl.gui.scene-graph :as scene-graph]
   [fungl.layout :as layout]
   [fungl.log :as log]
   [fungl.renderer :as renderer]
   [fungl.swing.root-renderer :as root-renderer]
   [fungl.util :as util]))

(defn hit-test-rectangle [{:keys [width height corner-arc-width corner-arc-height]} x y]
  (rectangle/contains width height corner-arc-width corner-arc-height x y))

(defn rectangle
  ([color corner-arc-width corner-arc-height]
   {:type ::rectangle
    :corner-arc-width corner-arc-width
    :corner-arc-height corner-arc-height
    :color color
    :image-function rectangle/create-buffered-image
    :draw-function rectangle/fill
    :image-function-parameter-keys [:color :width :height :corner-arc-width :corner-arc-height]
    :hit-test hit-test-rectangle})

  ([color corner-arc-width corner-arc-height width height]
   (assoc (rectangle color corner-arc-width corner-arc-height)
          :width width
          :height height)))

(defn- draw-rectangle-on-graphics [graphics width height draw-color fill-color line-width corner-arc-width corner-arc-height]
  (when fill-color
    (rectangle/fill graphics
                    fill-color
                    width
                    height
                    corner-arc-width
                    corner-arc-height))

  (when (> line-width 0)
    (rectangle/draw graphics
                    draw-color
                    line-width
                    width
                    height
                    corner-arc-width
                    corner-arc-height)))

(defn- draw-rectangle-2 [width height draw-color fill-color line-width corner-arc-width corner-arc-height]
  (let [buffered-image (buffered-image/create width height)]
    (draw-rectangle-on-graphics (buffered-image/get-graphics buffered-image)
                                width height draw-color fill-color line-width corner-arc-width corner-arc-height)
    buffered-image))

(def rectangle-node {:type ::rectangle
                     :image-function draw-rectangle-2
                     :draw-function draw-rectangle-on-graphics
                     :image-function-parameter-keys [:width :height :draw-color :fill-color :line-width :corner-arc-width :corner-arc-height]
                     :hit-test hit-test-rectangle})

(def default-rectangle-properties {:draw-color nil
                                   :line-width 0
                                   :fill-color [128 128 128 255]
                                   :corner-arc-size nil
                                   :corner-arc-width 0
                                   :corner-arc-height 0})

(defn rectangle-2 [& {:as properties
                      :keys [draw-color
                             line-width
                             fill-color
                             corner-arc-radius
                             corner-arc-width
                             corner-arc-height]}]

  (merge rectangle-node
         default-rectangle-properties
         properties
         (if corner-arc-radius
           {:corner-arc-width corner-arc-radius
            :corner-arc-height corner-arc-radius}
           {})))

(defn adapt-text-to-scale [node x-scale y-scale]
  (let [new-font-size (* (:font-size node)
                         (max x-scale y-scale))]
    (assoc node
           :font-size new-font-size
           :font (font/create (:font-file-path node)
                              new-font-size))))

(def liberation-sans-regular-path  (.getPath (io/resource "LiberationSans-Regular.ttf")))

(def courier-new (font/create-by-name "CourierNewPSMT" 30))

(util/defno text [string] {color [255 255 255 255]
                           font-size 30
                           font-file-path nil #_liberation-sans-regular-path
                           font nil
                           font-name nil}

  (assert (string? string))
  (assert (vector? color))
  (assert (number? font-size))

  (let [font (cond font
                   font

                   font-file-path
                   (font/create font-file-path font-size)

                   font-name
                   (font/create-by-name font-name font-size)

                   :else
                   courier-new)]
    {:type ::text
     :font-size font-size
     :font-file-path font-file-path
     :color color
     :font font
     :adapt-to-scale adapt-text-to-scale
     :string string
     :width (font/width font string)
     :height (font/height font)
     :image-function text/create-buffered-image
     :draw-function text/draw
     :image-function-parameter-keys [:color :font :string]}))

(defn text-area-adapt-to-space [color font string node available-width _available-height]
  (-> node
      (assoc :rows (if (and string (not= string ""))
                     (text/rows-for-text color
                                         font
                                         string
                                         available-width)
                     nil))
      (dissoc :adapt-to-space)))

(defn text-area-get-size [font node _available-width _available-height]
  (if-let [rows (:rows node)]
    (text/rows-size rows)
    {:width 0
     :height (font/height font)}))

(defn default-font []
  (font/create-by-name "CourierNewPSMT" 30)
  #_(font/create (.getPath (io/resource "LiberationSans-Regular.ttf"))
                 30))

(defn liberation-sans-regular [size]
  (font/create liberation-sans-regular-path
               size))

(defn text-area
  ([string color font]
   (assert (string? string)
           "Text area must be given a string")
   {:type ::text-area
    :color color
    :font font
    :string string
    :adapt-to-space [text-area-adapt-to-space color font string]

    :get-size [text-area-get-size font]

    :image-function text/create-buffered-image-for-rows
    :draw-function text/draw-rows
    :image-function-parameter-keys [:rows]})
  ([string color]
   (text-area string
              color
              (default-font)))
  ([string]
   (text-area string
              [255 255 255 255]
              (default-font))))

(defn static-text
  "Creates a text area whose rows are measured once for the given available
  width and height. Unlike text-area, it has no :adapt-to-space function, so
  layout does not remeasure or reflow the text when the available space
  changes."
  ([string available-width available-height]
   (static-text string [255 255 255 255] (default-font) available-width available-height))
  ([string color available-width available-height]
   (static-text string color (default-font) available-width available-height))
  ([string color font available-width available-height]
   (assert (string? string)
           "Static text must be given a string")
   {:type ::text-area
    :color color
    :font font
    :string string
    :rows (if (and string (not= string ""))
            (text/rows-for-text color font string available-width)
            nil)
    :available-width available-width
    :available-height available-height
    :get-size [text-area-get-size font]
    :image-function text/create-buffered-image-for-rows
    :draw-function text/draw-rows
    :image-function-parameter-keys [:rows]}))

(deftest test-static-text
  (let [font (default-font)
        node (static-text "one two three" [1.0 1.0 1.0] font 100 100)]
    (testing "measures the text once and does not adapt during layout"
      (is (not (contains? node :adapt-to-space)))
      (is (some? (:rows node)))
      (let [measured (layout/measure node 100 100)
            measured-with-more-space (layout/measure node 1000 1000)]
        (is (identical? (:rows node) (:rows measured)))
        (is (identical? (:rows node) (:rows measured-with-more-space)))
        (is (= (:width measured) (:width measured-with-more-space)))
        (is (= (:height measured) (:height measured-with-more-space)))))))

(defn buffered-image-coordinate [buffered-image-max image-max image-coordinate]
  (int (* image-coordinate
          (/ buffered-image-max
             image-max))))

(deftest buffered-image-coordinate-test
  (is (= 100
         (buffered-image-coordinate 100 100 100)))

  (is (= 0
         (buffered-image-coordinate 100 100 0)))

  (is (= 100
         (buffered-image-coordinate 100 200 200))))

(defn hit-test-image [{:keys [^java.awt.image.BufferedImage buffered-image width _height]} x y]
  (let [x (int (* x
                  (/ (- (.getWidth buffered-image)
                        1)
                     width)))
        y (int (* y
                  (/ (- (.getHeight buffered-image)
                        1)
                     width)))]
    (when (and (< x (.getWidth buffered-image))
               (< y (.getHeight buffered-image)))
      (= 255 (last (buffered-image/get-color buffered-image x y))))))

(defn image [^java.awt.image.BufferedImage buffered-image]
  {:type :image
   :buffered-image buffered-image
   :width (.getWidth buffered-image)
   :height (.getHeight buffered-image)
   :draw-function buffered-image/draw-image
   :image-function identity
   :image-function-parameter-keys [:buffered-image :width :height]
   :hit-test hit-test-image})

(defn layers [nodes]
  (->> nodes
       (group-by :z)
       (map (fn [[z layer-nodes]]
              {:z z
               :nodes layer-nodes
               :bounding-box (scene-graph/bounding-box nodes)}))))

(defn bounding-box-contains? [inner-bounding-box outer-bounding-box]
  (and (<= (:x outer-bounding-box)
           (:x inner-bounding-box))

       (<= (:y outer-bounding-box)
           (:y inner-bounding-box))

       (<= (+ (:x inner-bounding-box)
              (:width inner-bounding-box))
           (+ (:x outer-bounding-box)
              (:width outer-bounding-box)))

       (<= (+ (:y inner-bounding-box)
              (:height inner-bounding-box))
           (+ (:y outer-bounding-box)
              (:height outer-bounding-box)))))

(defn merge-contained-layer [inner-layer outer-layer]
  {:bounding-box (:bounding-box outer-layer)
   :nodes (concat (:nodes outer-layer)
                  (:nodes inner-layer))
   :z (:z inner-layer)})

(defn merge-contained-layers [layers]
  (if (empty? layers)
    layers
    (let [layers (sort-by :z layers)]
      (loop [previous-layer (first layers)
             layers (rest layers)
             merged-layers []]
        (let [layer (first layers)]
          (if (nil? layer)
            (conj merged-layers previous-layer)
            (if (bounding-box-contains? (:bounding-box layer)
                                        (:bounding-box previous-layer))
              (recur (merge-contained-layer layer
                                            previous-layer)
                     (rest layers)
                     merged-layers)
              (recur layer
                     (rest layers)
                     (conj merged-layers
                           previous-layer)))))))))

(deftest test-merge-contained-layers
  (is (= [{:bounding-box {:x 0, :y 0, :width 2, :height 2}, :nodes '(1 2), :z 1}]
         (merge-contained-layers [{:z 0 :nodes [1] :bounding-box {:x 0 :y 0 :width 2 :height 2}}
                                  {:z 1 :nodes [2] :bounding-box {:x 0 :y 0 :width 1 :height 1}}])))

  (is (= [{:z 0, :nodes [1], :bounding-box {:x 0, :y 0, :width 2, :height 2}}
          {:z 1, :nodes [2], :bounding-box {:x 0, :y 0, :width 10, :height 1}}]
         (merge-contained-layers [{:z 0 :nodes [1] :bounding-box {:x 0 :y 0 :width 2 :height 2}}
                                  {:z 1 :nodes [2] :bounding-box {:x 0 :y 0 :width 10 :height 1}}])))

  (is (= [{:z 0, :nodes [1], :bounding-box {:x 0, :y 0, :width 2, :height 2}}
          {:bounding-box {:x 0, :y 0, :width 10, :height 1}, :nodes '(2 3), :z 2}]
         (merge-contained-layers [{:z 0 :nodes [1] :bounding-box {:x 0 :y 0 :width 2 :height 2}}
                                  {:z 1 :nodes [2] :bounding-box {:x 0 :y 0 :width 10 :height 1}}
                                  {:z 2 :nodes [3] :bounding-box {:x 0 :y 0 :width 5 :height 1}}])))
  (is (= []
         (merge-contained-layers []))))

(defn transpose-nodes-to-bounding-box [bounding-box nodes]
  (map (fn [node]
         (scene-graph/transpose (- (:x bounding-box))
                                (- (:y bounding-box))
                                node))
       nodes))

(defn render-to-buffered-image [width height leaf-nodes]
  (let [buffered-image (buffered-image/create (min width
                                                   10000)
                                              (min height
                                                   10000))]

    (root-renderer/render-nodes (buffered-image/get-graphics buffered-image)
                                leaf-nodes)

    buffered-image))

(defn nodes-to-buffered-image-node [width height nodes]
  (image (render-to-buffered-image width height nodes)))

(defn layer-to-image [original-node nodes-to-image-node layer]
  (let [bounding-box (:bounding-box layer)]
    (assoc (nodes-to-image-node (:width bounding-box)
                                (:height bounding-box)
                                (transpose-nodes-to-bounding-box bounding-box
                                                                 (:nodes layer)))
           :width (:width bounding-box)
           :height (:height bounding-box)
           :id (:id original-node)
           :z (:z layer)
           :x (- (:x (:bounding-box layer))
                 (:x original-node))
           :y (- (:y (:bounding-box layer))
                 (:y original-node)))))

(defn render-to-images [nodes-to-image-node original-layout-node]
  ;; (println)
  ;; (prn 'render-to-images (:type original-layout-node) (:id original-layout-node)) ;; TODO: remove me

  (assoc original-layout-node
         :node (assoc (:node original-layout-node)
                      :type :rendered-to-images
                      :children (->> (renderer/apply-renderers! nil
                                                                original-layout-node)
                                     (scene-graph/leaf-nodes)
                                     (filter :draw-function)
                                     (layers)
                                     (merge-contained-layers)
                                     (map (partial layer-to-image
                                                   original-layout-node
                                                   nodes-to-image-node))
                                     (doall)))))

(defn- clip-render [_graphics original-node]
  (let [leaf-nodes (filter :draw-function
                           (scene-graph/scene-graph-nodes-in-view original-node
                                                                  (:width original-node)
                                                                  (:height original-node)))
        bounding-box (scene-graph/bounding-box leaf-nodes)
        clipped-bounding-box (scene-graph/rectangle-intersection bounding-box
                                                                 original-node)]
    (when clipped-bounding-box
      (merge clipped-bounding-box
             (image (render-to-buffered-image (:width clipped-bounding-box)
                                              (:height clipped-bounding-box)
                                              (map (fn [node]
                                                     (-> node
                                                         (assoc :x (min 0 (:x node)))
                                                         (assoc :y (min 0 (:y node)))))
                                                   leaf-nodes)))))))

(defn clip [child]
  {:children [child]
   :render clip-render
   :render-on-descend? true
   :type :clip})
