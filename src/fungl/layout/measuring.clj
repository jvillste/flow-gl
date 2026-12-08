(ns fungl.layout.measuring
  (:require [fungl.cache :as cache]
            [fungl.layout.placing :as placing]
            [fungl.callable :as callable]))

(defn size [node available-width available-height]
  (if-let [get-size (:get-size node)]
    (callable/call get-size
                   node
                   available-width
                   available-height)
    {:width (or (:width node)
                #_(when-some [child (first (:children node))]
                    (:width child))
                available-width)
     :height (or (:height node)
                 #_(when-some [child (first (:children node))]
                     (:height child))
                 available-height)}))

(defn add-size [node available-width available-height]
  (let [{:keys [width height]} (size node available-width available-height)]
    (assoc node
           :width width
           :height height)))

(defn make-layout [node]
  (if-let [make-layout-callable (:make-layout node)]
    (callable/call make-layout-callable node)
    (if (contains? node :children)
      (assoc node
             :children (placing/place-children-at-current-positions (:children node)))
      node)))
