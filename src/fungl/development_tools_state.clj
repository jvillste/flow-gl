(ns fungl.development-tools-state
  (:require
   [clojure.test :refer [deftest is]]))

;; This namespace must not depend on any other fungl or flow-gl namespace.
;; It is required by low level namespaces such as
;; fungl.swing.root-renderer, which are in turn required by the
;; development tools user interface. See fungl.development-tools.

(def ^:dynamic state-atom)
(def ^:dynamic application-bindings)

(defn state-bindings []
  {#'state-atom (atom {:show-development-tools? false})})

(defn start-event-handling! []
  (swap! state-atom assoc :event-handling-log []))

(defn start-rendering! []
  (swap! state-atom
         assoc
         :rendering-log
         {}))

(defn end-rendering! []
  (swap! state-atom
         assoc
         :saved-rendering-log
         (:rendering-log @state-atom)))

(defn swap-rendering-log! [function]
  (swap! state-atom update :rendering-log function))

(defn write-to-event-handling-log! [message]
  (swap! state-atom update :event-handling-log conj message))

(defn start-layout-diagnostics!
  []
  (swap! state-atom assoc
         :layout-warnings {}
         :layout-frame-warned-keys #{}))

(defn end-layout-diagnostics!
  []
  (swap! state-atom assoc :layout-diagnostics-updated? true))

(defn- add-layout-warning
  [state warning-type example]
  (update-in state [:layout-warnings warning-type]
             (fn [warning]
               (let [warning (or warning {:count 0 :example nil})]
                 (cond-> (update warning :count inc)
                   (nil? (:example warning))
                   (assoc :example example))))))

(defn record-layout-measurement!
  [node available-width available-height measured-node]
  (let [path (or (:compilation-path node) [:id (:id node)])
        available-size [available-width available-height]
        measured-size [(:width measured-node) (:height measured-node)]
        state @state-atom
        previous (get-in state [:layout-measurements path])
        already-warned? (contains? (:layout-frame-warned-keys state) path)
        available-size-changed? (and previous
                                     (not= available-size (:available-size previous)))
        measured-size-stable? (and previous
                                   (= measured-size (:measured-size previous)))
        warning-type (cond
                       (not available-size-changed?) nil
                       measured-size-stable? :available-size-changed-with-stable-measured-size
                       :else :available-size-changed)
        example {:path path
                 :node-type (:type node)
                 :previous-available-size (:available-size previous)
                 :current-available-size available-size
                 :measured-size measured-size}]
    (swap! state-atom
           (fn [state]
             (cond-> (assoc-in state [:layout-measurements path]
                               {:available-size available-size
                                :measured-size measured-size
                                :node-type (:type node)})
               (and warning-type (not already-warned?))
               (-> (add-layout-warning warning-type example)
                   (update :layout-frame-warned-keys (fnil conj #{}) path)))))))

(deftest test-layout-diagnostics
  (binding [state-atom (atom {})]
    (start-layout-diagnostics!)
    (let [node {:compilation-path [:example] :type :example-text}
          measured {:width 100 :height 20}]
      (record-layout-measurement! node 500 500 measured)
      (is (empty? (:layout-warnings @state-atom)))
      (start-layout-diagnostics!)
      (record-layout-measurement! node 600 500 measured)
      (is (= 1 (get-in @state-atom
                       [:layout-warnings :available-size-changed-with-stable-measured-size :count])))
      (start-layout-diagnostics!)
      (record-layout-measurement! node 700 500 (assoc measured :width 200))
      (is (= 1 (get-in @state-atom [:layout-warnings :available-size-changed :count])))
      (is (= [:example]
             (get-in @state-atom
                     [:layout-warnings :available-size-changed :example :path]))))
    (start-layout-diagnostics!)
    (is (empty? (:layout-warnings @state-atom)))))
