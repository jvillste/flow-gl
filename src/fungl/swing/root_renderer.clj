(ns fungl.swing.root-renderer
  (:require
   [flow-gl.graphics.rectangle :as rectangle]
   [fungl.color :as color]
   [fungl.render :as render]
   [fungl.development-tools-state :as development-tools-state])
  (:import
   (java.awt.geom AffineTransform)
   java.awt.Color))

(defn render-nodes [^java.awt.Graphics2D graphics nodes]
  #_(println "render-nodes" (count nodes)
             ;;           (first (call-stack/callers))
             )

  (development-tools-state/swap-rendering-log! (fn [log]
                                                 (update log :node-counts
                                                         (fn [node-counts]
                                                           (merge-with +
                                                                       (or node-counts {})
                                                                       (frequencies (map :type nodes)))))))
  (let [transform (AffineTransform.)]
    (doseq [node nodes]
      (.setToTranslation transform (:x node) (:y node))
      (.setTransform graphics transform)

      ;; (prn 'drawing (:draw-function node) (:id node))

      (apply (:draw-function node)
             graphics
             (render/image-function-parameters node)))))
