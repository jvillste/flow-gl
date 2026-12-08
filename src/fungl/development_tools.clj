(ns fungl.development-tools
  (:require
   [clojure.pprint :as pprint]
   [flow-gl.graphics.font :as font]
   [flow-gl.gui.mouse :as mouse]
   [flow-gl.gui.scene-graph :as scene-graph]
   [flow-gl.gui.visuals :as visuals]
   [fungl.component.text-area :as text-area]
   [fungl.development-tools-state :as development-tools-state]
   [fungl.layouts :as layouts]))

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

(def layout-warning-descriptions
  {:available-size-changed
   "available size changed, measured size changed"
   :available-size-changed-with-stable-measured-size
   (str "available size changed, measured size stayed the same. "
        "This means layout was not cached even if the result stayed the same.")})

(defn layout-cache-warnings-view
  [warnings]
  (if (seq warnings)
    (layouts/vertically-2 {:margin 4}
                          (for [[warning-type {:keys [count example]}] (sort-by key warnings)]
                            (layouts/vertically-2 {}
                                                  (text (str (get layout-warning-descriptions
                                                                  warning-type
                                                                  (name warning-type))
                                                             ": "
                                                             count)
                                                        {:font bold-font
                                                         :color [255 200 100 255]})
                                                  (text (pr-str example)))))
    (text "none")))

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

                                     (property "nodes under mouse:"
                                               (layouts/vertically-2 {}
                                                                     (for [row (map (fn [node]
                                                                                      [(:compilation-path node)
                                                                                       (:type node)])
                                                                                    (:nodes-under-mouse @(get development-tools-state/application-bindings
                                                                                                              #'mouse/state-atom)))]
                                                                       (text (pr-str row))))
                                               #_(text (string/join ", " (map pr-str (map (fn [node]
                                                                                            [(:compilation-path node)
                                                                                             (:type node)])
                                                                                          (:nodes-under-mouse @mouse/state-atom))))))

                                     (property "event handling log:"
                                               (layouts/vertically-2 {}
                                                                     (concat (let [row-count (count (:event-handling-log @development-tools-state/state-atom))]
                                                                               (when (< 10 row-count)
                                                                                 [(text (str "last 10 rows out of " row-count  " rows."))]))
                                                                             (for [row (take-last 10 (:event-handling-log @development-tools-state/state-atom))]
                                                                               (text row)))))

                                     (property "layout cache warnings:"
                                               (layout-cache-warnings-view
                                                (:layout-warnings @development-tools-state/state-atom)))

                                     (property "event handling log:"
                                               (text (with-out-str (pprint/pprint (:rendering-log @development-tools-state/state-atom)))))

                                     #_(property "focused keyboard event handler:"
                                                 (util/function-name (first (:keyboard-event-handler (:focused-node @keyboard/state-atom))))))))

(defn node-highlights-view [scene-graph]
  (layouts/superimpose (for [node (scene-graph/flatten scene-graph)]
                         (merge (visuals/rectangle-2 :fill-color [1.0 0.1 1.0 0.1])
                                (select-keys node [:x :y :width :height])))))

(defn development-tools-view [scene-graph]
  (layouts/superimpose (when (:highlight-nodes? development-tools-state/state-atom)
                             [node-highlights-view scene-graph])
                       [development-information-view scene-graph]))
