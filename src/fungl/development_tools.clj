(ns fungl.development-tools
  (:require
   [clojure.core.async :as async]
   [clojure.test :refer [deftest is]]
   [flow-gl.csp :as csp]
   [flow-gl.gui.animation :as animation]
   [flow-gl.gui.keyboard :as keyboard]
   [flow-gl.gui.mouse :as mouse]
   [flow-gl.gui.scene-graph :as scene-graph]
   [flow-gl.gui.stateful :as stateful]
   [flow-gl.gui.window :as window]
   [flow-gl.swing.window :as swing-window]
   [flow-gl.tools.trace :as trace]
   [fungl.cache :as cache]
   [fungl.component :as component]
   [fungl.depend :as depend]
   [fungl.dependable-atom :as dependable-atom]
   [fungl.id-comparator :as id-comparator]
   [fungl.layout :as layout]
   [fungl.node-image-cache :as node-image-cache]
   [fungl.renderer :as renderer]
   [fungl.swing.root-renderer :as swing-root-renderer]
   [fungl.util :as util]
   [fungl.view-compiler :as view-compiler]
   [logga.core :as logga]
   [taoensso.tufte :as tufte]
   [fungl.layouts :as layouts]
   [fungl.component.text-area :as text-area]

   [flow-gl.graphics.font :as font]
   [flow-gl.gui.visuals :as visuals]
   [clojure.string :as string]
   [fungl.hierarchical-identity-cache :as hierarchical-identity-cache]))

(def ^:dynamic state-atom)

(defn state-bindings []
  {#'state-atom (atom {})})

(defn start-event-handling! []
  (swap! state-atom assoc :event-handling-log []))

(defn write-to-event-handling-log! [message]
  (swap! state-atom update :event-handling-log conj message))

(def font (font/create-by-name "CourierNewPSMT" 40))
(def bold-font (font/create-by-name "CourierNewPS-BoldMT" 40))

(defn text [string & [{:keys [font color] :or {font font
                                               color [255 255 255 255]}}]]
  (text-area/text (str string)
                  color
                  font))

(defn property [label value]
  (layouts/horizontally-2 {:margin 20}
                          (text label
                                {:font bold-font
                                 :color [100 200 100 255]})
                          (layouts/with-maximum-size 2500 nil value)))

(defn scene-graph-view [scene-graph]
  (text "foo"))

(defn development-information-view [scene-graph]
  (layouts/box 10
               (visuals/rectangle-2 :fill-color [0.2 0.2 0.2 1.0])
               (layouts/vertically-2 {:margin 20}
                                     #_(property "view functions:"
                                                 (text (string/join " " (map util/function-name (remove nil? (map :view-function (scene-graph/path-to scene-graph
                                                                                                                                                      (:focused-node-id @keyboard/state-atom))))))))
                                     #_(property "command sets:"
                                                 (text (string/join " " (map pr-str (remove nil? (map :name (map :command-set (scene-graph/path-to scene-graph
                                                                                                                                                   (:focused-node-id @keyboard/state-atom)))))))))
                                     #_(property "focused node id:"
                                                 (text (:focused-node-id @keyboard/state-atom)))

                                     #_(property "scene graph"
                                                 (scene-graph-view scene-graph))

                                     #_(property "nodes under mouse:"
                                                 (layouts/vertically-2 {}
                                                                       (for [row (map (fn [node]
                                                                                        [(:compilation-path node)
                                                                                         (:type node)])
                                                                                      (:nodes-under-mouse @mouse/state-atom))]
                                                                         (text (pr-str row))))
                                                 #_(text (string/join ", " (map pr-str (map (fn [node]
                                                                                              [(:compilation-path node)
                                                                                               (:type node)])
                                                                                            (:nodes-under-mouse @mouse/state-atom))))))

                                     (property "event handling log:"
                                               (layouts/vertically-2 {}
                                                                     (concat (let [row-count (count (:event-handling-log @state-atom))]
                                                                               (when (< 10 row-count)
                                                                                 [(text (str "last 10 rows out of " row-count  " rows."))]))
                                                                             (for [row (take-last 10 (:event-handling-log @state-atom))]
                                                                               (text row)))))

                                     #_(property "focused keyboard event handler:"
                                                 (util/function-name (first (:keyboard-event-handler (:focused-node @keyboard/state-atom))))))))

(defn node-highlights-view [scene-graph]
  (layouts/superimpose (for [node (scene-graph/flatten scene-graph)]
                         (merge (visuals/rectangle-2 :fill-color [1.0 0.1 1.0 0.1])
                                (select-keys node [:x :y :width :height])))))

(defn development-tools-view [scene-graph highlight-nodes?]
  (layouts/superimpose (when highlight-nodes?
                         [node-highlights-view scene-graph])
                       [development-information-view scene-graph]))
