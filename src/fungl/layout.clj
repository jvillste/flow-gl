(ns fungl.layout
  (:require
   clojure.data
   [clojure.spec.alpha :as spec]
   [flow-gl.gui.scene-graph :as scene-graph]
   [fungl.callable :as callable]
   [fungl.development-tools-state :as development-tools-state]
   [fungl.hierarchical-identity-cache :as hierarchical-identity-cache]
   [fungl.layout.measuring :as measuring]
   [fungl.layout.placing :as placing]
   [fungl.view-compiler :as view-compiler]))

(def ^:dynamic layout-node-cache-atom)
(def ^:dynamic adapt-to-space-cache-atom)

(defn state-bindings []
  {#'layout-node-cache-atom (hierarchical-identity-cache/create-cache-atom)
   #'adapt-to-space-cache-atom (hierarchical-identity-cache/create-cache-atom)})

(spec/def ::available-width int?)
(spec/def ::available-height int?)
(spec/def ::node-with-space (spec/keys :req-un [::available-width ::available-height]))

(defn adapt-to-space [node available-width available-height]
  (if-some [adapt-to-space-callable (:adapt-to-space node)]
    (adapt-to-space (->> (callable/call-with-hierarchical-identity-cache view-compiler/compile-node-cache-atom
                                                                         (:compilation-path node)
                                                                         0
                                                                         adapt-to-space-callable
                                                                         node
                                                                         available-width
                                                                         available-height)
                         (view-compiler/call-compile-node-with-cache (:id node)
                                                                     (conj (:compilation-path node)
                                                                           :adapt-to-space)))
                    available-width available-height)
    node))

(defn log-node [message node]
  (println message (:id node) (System/identityHashCode node))
  node)

(declare cached-measure)

(defn- measure-children
  [node children available-width available-height]
  (let [children (if (vector? children)
                   children
                   (vec children))
        default-area {:available-width (or (:width node)
                                           available-width)
                      :available-height (or (:height node)
                                            available-height)}
        available-areas (when-some [available-area-for-children (:available-area-for-children node)]
                          (vec (available-area-for-children node
                                                            available-width
                                                            available-height)))
        result (transient [])]
    (dotimes [index (count children)]
      (let [available-area (if available-areas
                             (nth available-areas index default-area)
                             default-area)]
        (conj! result
               (cached-measure (nth children index)
                               (:available-width available-area)
                               (:available-height available-area)))))
    (persistent! result)))

(defn measure [node available-width available-height]
  (let [node (adapt-to-space node available-width available-height)
        node (if (some? (:children node))
               (update node :children
                       #(measure-children node
                                          %
                                          available-width
                                          available-height))
               node)]
    (measuring/add-size node available-width available-height)))

(defn cached-measure [node available-width available-height]
  (let [measured-node (hierarchical-identity-cache/call-with-cache view-compiler/compile-node-cache-atom
                                                                   (:compilation-path node)
                                                                   1
                                                                   measure
                                                                   node
                                                                   available-width
                                                                   available-height)]
    (when (:show-development-tools? @development-tools-state/state-atom)
      (development-tools-state/record-layout-measurement! node available-width available-height measured-node))
    measured-node))

(declare cached-make-layout)

(defn- make-layout-children
  [children]
  (let [children (if (vector? children)
                   children
                   (vec children))
        result (transient [])]
    (dotimes [index (count children)]
      (conj! result (cached-make-layout (nth children index))))
    (persistent! result)))

(defn make-layout [node]
  (let [node (measuring/make-layout node)]
    (if (some? (:children node))
      (update node :children make-layout-children)
      node)))

(defn cached-make-layout [node]
  (hierarchical-identity-cache/call-with-cache view-compiler/compile-node-cache-atom
                                               (:compilation-path node)
                                               1
                                               make-layout
                                               node))

(defn layout-node-in-two-passes [node available-width available-height]
  (-> node
      (cached-measure available-width available-height)
      (cached-make-layout)))

(defn- layout-root [scene-graph available-width available-height]
  (placing/place-child (layout-node-in-two-passes scene-graph available-width available-height)
                       (or (:x scene-graph)
                           0)
                       (or (:y scene-graph)
                           0)
                       (or (:width scene-graph)
                           available-width)

                       (or (:height scene-graph)
                           available-height)))

(defn layout-scene-graph [scene-graph available-width available-height]
  (hierarchical-identity-cache/with-cache-cleanup layout-node-cache-atom
    (hierarchical-identity-cache/with-cache-cleanup adapt-to-space-cache-atom
      (let [layouted-scene-graph (hierarchical-identity-cache/call-with-cache view-compiler/compile-node-cache-atom
                                                                              (:compilation-path scene-graph)
                                                                              1
                                                                              layout-root
                                                                              scene-graph
                                                                              available-width
                                                                              available-height)]
        ;; (prn)
        ;; (prn (hierarchical-identity-cache/statistics layout-node-cache-atom))
        ;; (prn (hierarchical-identity-cache/statistics adapt-to-space-cache-atom))
        layouted-scene-graph))))

(defn layouted [create-scene-graph]
  (fn [width height]
    (-> (create-scene-graph)
        (layout-scene-graph width height))))

(def layout-keys [:type :local-id :id :x :y :width :height :available-width :available-height :children :view-call? :can-gain-focus? #_:keyboard-event-handler])

(defn select-layout-keys [scene-graph]
  (scene-graph/map-nodes #(select-keys % layout-keys)
                         scene-graph))
