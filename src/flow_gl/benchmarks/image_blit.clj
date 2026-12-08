(ns flow-gl.benchmarks.image-blit
  "Java2D image blit benchmark.

  Usage:

    lein run -m flow-gl.benchmarks.image-blit IMAGE-COUNT IMAGE-WIDTH IMAGE-HEIGHT DURATION-SECONDS

  Optional final arguments are WINDOW-WIDTH and WINDOW-HEIGHT. For example:

    lein run -m flow-gl.benchmarks.image-blit 500 32 32 10 1200 800

  The benchmark opens a window through flow-gl.swing.window, creates the
  requested number of ARGB BufferedImages, and draws all of them every frame
  while animating their positions."
  (:require
   [flow-gl.graphics.buffered-image :as buffered-image]
   [flow-gl.gui.window :as window]
   [flow-gl.swing.window :as swing-window])
  (:import
   (java.awt Color Graphics2D RenderingHints)
   (java.awt.image BufferedImage)
   (java.util Random)))

(defn- parse-integer
  [value default]
  (if value
    (Integer/parseInt value)
    default))

(defn- parse-double
  [value default]
  (if value
    (Double/parseDouble value)
    default))

(defn- create-image
  [^Random random width height]
  (let [image (buffered-image/create width height)
        ^Graphics2D graphics (.createGraphics image)]
    (try
      (.setColor graphics (Color. (.nextFloat random)
                                  (.nextFloat random)
                                  (.nextFloat random)
                                  0.8))
      (.fillRect graphics 0 0 width height)
      (.setColor graphics (Color. 1.0 1.0 1.0 0.5))
      (.drawLine graphics 0 0 width height)
      (finally
        (.dispose graphics)))
    image))

(defn- initialize-positions!
  [positions image-count window-width window-height image-width image-height ^Random random]
  (dotimes [image-index image-count]
    (let [position-index (* 4 image-index)]
      (aset-double positions position-index
                   (* (.nextDouble random) (max 1 (- window-width image-width))))
      (aset-double positions (inc position-index)
                   (* (.nextDouble random) (max 1 (- window-height image-height))))
      (aset-double positions (+ position-index 2)
                   (- (* 2.0 (.nextDouble random)) 1.0))
      (aset-double positions (+ position-index 3)
                   (- (* 2.0 (.nextDouble random)) 1.0)))))

(defn- update-positions!
  [positions image-count window-width window-height image-width image-height elapsed-seconds]
  (let [speed 240.0]
    (dotimes [image-index image-count]
      (let [position-index (* 4 image-index)
            x (+ (aget positions position-index)
                 (* (aget positions (+ position-index 2)) speed elapsed-seconds))
            y (+ (aget positions (inc position-index))
                 (* (aget positions (+ position-index 3)) speed elapsed-seconds))
            x (cond
                (> x window-width) (- (- image-width))
                (< x (- image-width)) window-width
                :else x)
            y (cond
                (> y window-height) (- (- image-height))
                (< y (- image-height)) window-height
                :else y)]
        (aset-double positions position-index x)
        (aset-double positions (inc position-index) y)))))

(defn- draw-frame!
  [^Graphics2D graphics images positions window-width window-height]
  (.setColor graphics Color/BLACK)
  (.fillRect graphics 0 0 window-width window-height)
  (.setRenderingHint graphics
                     RenderingHints/KEY_INTERPOLATION
                     RenderingHints/VALUE_INTERPOLATION_NEAREST_NEIGHBOR)
  (dotimes [image-index (count images)]
    (let [position-index (* 4 image-index)]
      (.drawImage graphics
                  ^BufferedImage (nth images image-index)
                  (int (aget positions position-index))
                  (int (aget positions (inc position-index)))
                  nil))))

(def default-options
  {:image-count 500
   :image-width 32
   :image-height 32
   :duration-seconds 10.0
   :window-width 1200
   :window-height 800})

(defn run-benchmark!
  "Runs the image blit benchmark and returns its result map.

  All options are optional and default to `default-options`:

    :image-count
    :image-width
    :image-height
    :duration-seconds
    :window-width
    :window-height

  Call it directly from the REPL:

    (run-benchmark!)
    (run-benchmark! {:image-count 1000
                     :image-width 64
                     :image-height 64
                     :duration-seconds 5})"
  ([] (run-benchmark! {}))
  ([options]
   (let [{:keys [image-count image-width image-height duration-seconds
                 window-width window-height]}
         (merge default-options options)
         random (Random. 1)
         images (mapv (fn [_] (create-image random image-width image-height))
                      (range image-count))
         positions (double-array (* 4 image-count))
         draw-nanoseconds (atom 0)
         benchmark-window (swing-window/create window-width window-height)]
     (initialize-positions! positions image-count window-width window-height
                            image-width image-height random)
     (println :image-count image-count
              :image-size [image-width image-height]
              :window-size [window-width window-height]
              :duration-seconds duration-seconds)
     (try
       (let [start-nanoseconds (System/nanoTime)
             end-nanoseconds (+ start-nanoseconds
                                (long (* duration-seconds 1000000000.0)))]
         (loop [frame-count 0
                previous-nanoseconds start-nanoseconds]
           (let [now-nanoseconds (System/nanoTime)]
             (if (>= now-nanoseconds end-nanoseconds)
               (let [elapsed-seconds (/ (- now-nanoseconds start-nanoseconds)
                                        1000000000.0)
                     frames-per-second (/ frame-count elapsed-seconds)
                     draw-milliseconds (/ (double @draw-nanoseconds)
                                          (double frame-count)
                                          1000000.0)
                     result {:image-count image-count
                             :image-size [image-width image-height]
                             :window-size [window-width window-height]
                             :frames frame-count
                             :elapsed-seconds elapsed-seconds
                             :frames-per-second frames-per-second
                             :frame-milliseconds (/ 1000.0 frames-per-second)
                             :draw-milliseconds draw-milliseconds
                             :draw-frames-per-second (/ 1000.0 draw-milliseconds)
                             :image-megapixels (/ (* (double image-count)
                                                     (double image-width)
                                                     (double image-height))
                                                  1000000.0)}]
                 (println :frames frame-count
                          :elapsed-seconds (format "%.2f" elapsed-seconds)
                          :frames-per-second (format "%.2f" frames-per-second)
                          :frame-milliseconds (format "%.2f"
                                                      (:frame-milliseconds result))
                          :draw-milliseconds (format "%.2f"
                                                     draw-milliseconds)
                          :draw-frames-per-second (format "%.2f"
                                                          (/ 1000.0 draw-milliseconds))
                          :images image-count
                          :image-megapixels (format "%.2f"
                                                    (:image-megapixels result)))
                 result)
               (let [elapsed-seconds (min 0.1
                                          (/ (- now-nanoseconds previous-nanoseconds)
                                             1000000000.0))]
                 (update-positions! positions image-count window-width window-height
                                    image-width image-height elapsed-seconds)
                 (window/with-gl benchmark-window graphics
                   (draw-frame! graphics images positions window-width window-height))
                 (recur (inc frame-count) now-nanoseconds))))))
       (finally
         (window/close benchmark-window))))))

(defn -main
  [& arguments]
  (let [[image-count-argument
         image-width-argument
         image-height-argument
         duration-argument
         window-width-argument
         window-height-argument] arguments]
    (run-benchmark! {:image-count (parse-integer image-count-argument (:image-count default-options))
                     :image-width (parse-integer image-width-argument (:image-width default-options))
                     :image-height (parse-integer image-height-argument (:image-height default-options))
                     :duration-seconds (parse-double duration-argument (:duration-seconds default-options))
                     :window-width (parse-integer window-width-argument (:window-width default-options))
                     :window-height (parse-integer window-height-argument (:window-height default-options))})))

(comment
  (run-benchmark!)
  (run-benchmark! {:image-count 1000
                   :image-width 64
                   :image-height 64
                   :duration-seconds 5})
  (run-benchmark! {:image-count 2000
                   :image-width 16
                   :image-height 16
                   :duration-seconds 5}))
