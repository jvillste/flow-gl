(ns flow-gl.gui.mouse
  (:require [clojure.set :as set]
            [clojure.spec.alpha :as spec]
            [clojure.spec.test.alpha :as spec-test]
            [clojure.test :refer [deftest is testing]]
            [flow-gl.gui.scene-graph :as scene-graph]
            [fungl.callable :as callable]))

(spec/def ::mouse-event (spec/keys :req-un [:scene-graph/x :scene-graph/y]))

(defn nodes-in-coordinates-in-one-containing-root
  ([containing-root target-global-x target-global-y]
   (nodes-in-coordinates-in-one-containing-root containing-root
                                                (if (scene-graph/dimensions-in-coordinates? (:global-x containing-root)
                                                                                            (:global-y containing-root)
                                                                                            (:width containing-root)
                                                                                            (:height containing-root)
                                                                                            target-global-x
                                                                                            target-global-y)
                                                  [(assoc containing-root
                                                          :global-z (or (:global-z containing-root) 0))]
                                                  [])
                                                (- (or (:global-x containing-root) 0)
                                                   (or (:x containing-root) 0))
                                                (- (or (:global-y containing-root) 0)
                                                   (or (:y containing-root) 0))
                                                (- (or (:global-z containing-root) 0)
                                                   (or (:z containing-root) 0))
                                                target-global-x
                                                target-global-y))

  ([node nodes-in-coordinates parent-x parent-y parent-z target-global-x target-global-y]
   (let [node-global-x (+ parent-x (or (:x node)
                                       0))
         node-global-y (+ parent-y (or (:y node)
                                       0))
         node-global-z (+ parent-z (or (:z node)
                                       0))]
     (if (:children node)
       (loop [nodes-in-coordinates nodes-in-coordinates
              contained-children (filter (fn [child]
                                           (scene-graph/parent-contains-child? node child))
                                         (:children node))]
         (if-let [contained-child (first contained-children)]
           (if (scene-graph/dimensions-in-coordinates? (+ node-global-x
                                                          (:x contained-child))
                                                       (+ node-global-y
                                                          (:y contained-child))
                                                       (:width contained-child)
                                                       (:height contained-child)
                                                       target-global-x
                                                       target-global-y)
             (recur (nodes-in-coordinates-in-one-containing-root contained-child
                                                                 (conj nodes-in-coordinates
                                                                       (assoc contained-child
                                                                              :global-z (+ node-global-z
                                                                                           (or (:z contained-child) 0))))
                                                                 node-global-x
                                                                 node-global-y
                                                                 node-global-z
                                                                 target-global-x
                                                                 target-global-y)
                    (rest contained-children))

             (recur nodes-in-coordinates
                    (rest contained-children)))

           nodes-in-coordinates))
       nodes-in-coordinates))))

(deftest test-nodes-in-coordinates-in-one-containing-root
  (is (= []
         (nodes-in-coordinates-in-one-containing-root {:x 10 :y 0 :width 100 :height 100 :global-x 10 :global-y 0}
                                                      0
                                                      0)))

  (is (= [{:x 10, :y 0, :width 100, :height 100, :global-x 10, :global-y 0, :global-z 0}]
         (nodes-in-coordinates-in-one-containing-root {:x 10 :y 0 :width 100 :height 100 :global-x 10 :global-y 0}
                                                      10
                                                      0)))

  (is (= [{:x 10,
           :y 0,
           :width 100,
           :height 100,
           :global-x 10,
           :global-y 0,
           :global-z 0,
           :children
           [{:x 5,
             :y 0,
             :width 1000,
             :height 100,
             :children [{:x 10, :y 10, :width 100, :height 1000}]}
            {:x 0, :y 0, :width 100, :height 100}]}
          {:x 0, :y 0, :width 100, :height 100, :global-z 0}]
         (nodes-in-coordinates-in-one-containing-root {:x 10 :y 0 :width 100 :height 100 :global-x 10, :global-y 0
                                                       :children [{:x 5 :y 0 :width 1000 :height 100
                                                                   :children [{:x 10 :y 10 :width 100 :height 1000}]}
                                                                  {:x 0 :y 0 :width 100 :height 100}]}
                                                      20
                                                      0))))

(deftest test-nodes-in-coordinates-uses-the-global-position-of-the-containing-root
  (let [child {:x 5 :y 5 :width 20 :height 20}
        containing-root {:x 10 :y 10 :width 100 :height 100
                         :global-x 510 :global-y 310
                         :children [child]}]
    (testing "finds the root and its child at their global positions"
      (is (= [(assoc containing-root :global-z 0)
              (assoc child :global-z 0)]
             (nodes-in-coordinates-in-one-containing-root containing-root
                                                          520
                                                          320))))
    (testing "does not find them at their positions inside the original parent"
      (is (= []
             (nodes-in-coordinates-in-one-containing-root containing-root
                                                          20
                                                          20))))))

(defn nodes-in-coordinates [containing-roots global-x global-y]
  (mapcat (fn [containing-root]
            (nodes-in-coordinates-in-one-containing-root containing-root
                                                         global-x
                                                         global-y))
          containing-roots))

(defn call-mouse-event-handler-for-node [event node]
  (let [event-after-call (callable/call (:mouse-event-handler node)
                                        node
                                        (if (and (:x event) (:y event))
                                          (assoc event
                                                 :local-x (- (:x event)
                                                             (:x node))
                                                 :local-y (- (:y event)
                                                             (:y node)))
                                          event))]

    (when (not (or (= :stop event-after-call)
                   (not (spec/invalid? (spec/conform ::mouse-event event-after-call)))))
      (throw (ex-info "Handler did not return valid mouse event or :stop"
                      {:returned-event event-after-call
                       :node node})))

    event-after-call))

(spec/fdef call-mouse-event-handler-for-node
  :args (spec/cat :event ::mouse-event
                  :node ::scene-graph/node))

(defn call-mouse-event-handlers-for-nodes [event nodes]
  (loop [event event
         nodes nodes]
    (if-some [node (first nodes)]
      (let [new-event (call-mouse-event-handler-for-node event
                                                         node)]
        (if (= :stop new-event)
          :stop
          (recur new-event
                 (rest nodes))))
      event)))

(defn call-mouse-event-handlers-2! [nodes-under-mouse event]

  #_(when (= :mouse-clicked (:type event))
      (def nodes-under-mouse nodes-under-mouse))

  ;; The nodes are sorted by their z value so that the topmost node gets the
  ;; event as the target of the click, no matter in which order the nodes were
  ;; found.
  (let [nodes-with-mouse-event-handlers (->> nodes-under-mouse
                                             (filter :mouse-event-handler)
                                             (sort-by #(or (:global-z %) 0)))]
    (when (not (empty? nodes-with-mouse-event-handlers))
      (let [parent-nodes (drop-last nodes-with-mouse-event-handlers)
            target-node (last nodes-with-mouse-event-handlers)

            event (call-mouse-event-handlers-for-nodes (assoc event
                                                              :nodes-under-mouse nodes-under-mouse
                                                              :handling-phase :going-down)
                                                       parent-nodes)]
        (when (not (= :stop event))
          (let [event (call-mouse-event-handler-for-node (assoc event :handling-phase :on-target)
                                                         target-node)]
            (when (not (= :stop event))
              (call-mouse-event-handlers-for-nodes (assoc event :handling-phase :coming-up)
                                                   (reverse parent-nodes)))))))))

(deftest test-call-mouse-event-handlers-2!-calls-the-topmost-node-as-the-target
  (let [calls (atom [])
        make-node (fn [name global-z]
                    {:type name
                     :global-z global-z
                     :x 0
                     :y 0
                     :width 10
                     :height 10
                     :mouse-event-handler (fn [_node event]
                                            (swap! calls conj [name (:handling-phase event)])
                                            event)})]
    (call-mouse-event-handlers-2! [(make-node :bottom 0)
                                   (make-node :top 1)]
                                  {:type :mouse-clicked :x 5 :y 5})
    (is (= [[:bottom :going-down]
            [:top :on-target]
            [:bottom :coming-up]]
           @calls))))

(spec/fdef call-mouse-event-handlers
  :args (spec/cat :nodes-with-mouse-event-handlers (spec/coll-of ::scene-graph/node)
                  :event ::mouse-event))

(defn call-handler-for-node [nodes-by-id id event]
  (let [node (get nodes-by-id
                  id)]
    ((:mouse-event-handler node)
     node
     event)))

(defn send-mouse-over-events [previous-mouse-event-handler-nodes-by-id current-mouse-event-handler-nodes-by-id]
  (let [previous-id-set (apply hash-set (keys previous-mouse-event-handler-nodes-by-id))
        current-id-set (apply hash-set (keys current-mouse-event-handler-nodes-by-id))]

    (doseq [id (set/difference current-id-set
                               previous-id-set)]
      (call-handler-for-node current-mouse-event-handler-nodes-by-id
                             id
                             {:type :mouse-entered
                              :handling-phase :on-target}))

    (doseq [id (set/difference previous-id-set
                               current-id-set)]
      (call-handler-for-node previous-mouse-event-handler-nodes-by-id
                             id
                             {:type :mouse-left
                              :handling-phase :on-target}))

    current-mouse-event-handler-nodes-by-id))

(defn send-nodes-under-mouse-changed-events [previous-nodes-under-mouse current-nodes-under-mouse]
  (if (not= previous-nodes-under-mouse current-nodes-under-mouse)
    (let [affected-mouse-event-handler-nodes (reduce (fn [handlers node]
                                                       (if (and (:id node)
                                                                (:mouse-event-handler node))
                                                         (assoc handlers
                                                                (:id node)
                                                                node)
                                                         handlers))
                                                     {}
                                                     (concat previous-nodes-under-mouse
                                                             current-nodes-under-mouse))]

      (doseq [node (vals affected-mouse-event-handler-nodes)]
        (callable/call (:mouse-event-handler node)
                       node
                       {:type :nodes-under-mouse-changed
                        :handling-phase :on-target
                        :nodes-under-mouse current-nodes-under-mouse})))))

(spec/fdef send-mouse-over-events
  :args (spec/cat :previous-mouse-event-handlers-by-id (spec/map-of (constantly true) ::scene-graph/node)
                  :current-mouse-event-handler-nodes-by-id (spec/map-of (constantly true) ::scene-graph/node))
  :ret map?)

#_(defn send-uncovered-mouse-over-events [previous-uncovered-mouse-event-handler-node current-uncovered-mouse-event-handler-node]
    (if (not= (:id previous-uncovered-mouse-event-handler-node)
              (:id current-uncovered-mouse-event-handler-node))
      (when previous-uncovered-mouse-event-handler-node
        ((:mouse-event-handler previous-uncovered-mouse-event-handler-node)
         previous-uncovered-mouse-event-handler-node
         {:type :uncovered-mouse-left
          :handling-phase :on-target}))

      (when current-uncovered-mouse-event-handler-node
        ((:mouse-event-handler current-uncovered-mouse-event-handler-node)
         current-uncovered-mouse-event-handler-node
         {:type :uncovered-mouse-entered
          :handling-phase :on-target}))))

(deftest send-mouse-over-events-test
  (spec-test/instrument `send-mouse-over-events)

  (is (= {}
         (send-mouse-over-events {1 {:mouse-event-handler (fn [node event])
                                     :x 0
                                     :y 0}}
                                 []))))

(defn initialize-state []
  {:mouse-event-handler-nodes-under-mouse-by-id {}})

(defn nodes-by-id [nodes]
  (reduce (fn [nodes-by-id node]
            (assoc nodes-by-id (:id node) node))
          {}
          nodes))

(defn send-mouse-over-events-and-update-state [state]

  (send-nodes-under-mouse-changed-events (:previous-nodes-under-mouse state)
                                         (:nodes-under-mouse state))

  (assoc state
         :previous-nodes-under-mouse (:nodes-under-mouse state)))

(defn update-nodes-under-mouse [state]
  (assoc state
         :nodes-under-mouse
         (if (and (:mouse-x state)
                  (:mouse-y state))
           (nodes-in-coordinates (:containing-roots state)
                                 (:mouse-x state)
                                 (:mouse-y state))
           [])))

(defn handle-mouse-event [state event]
  (let [state (if (and (= (:x event)
                          (:mouse-x event))
                       (= (:y event)
                          (:mouse-y event)))
                state
                (-> state
                    (assoc :mouse-x (:x event)
                           :mouse-y (:y event))
                    (update-nodes-under-mouse)))
        #_nodes-under-mouse #_(nodes-in-coordinates (:scene-graph state)
                                                    (:x event)
                                                    (:y event))
        #_uncovered-node-under-mouse #_(last (:nodes-under-mouse state))
        #_mouse-event-handler-nodes-under-mouse #_(filter :mouse-event-handler
                                                          (:nodes-under-mouse state))]

    #_(call-mouse-event-handlers  mouse-event-handler-nodes-under-mouse
                                  (assoc event
                                         :covered (not (:mouse-event-handler uncovered-node-under-mouse))))

    (call-mouse-event-handlers-2! (:nodes-under-mouse state)
                                  event)

    (send-mouse-over-events-and-update-state state)))

(defn handle-new-scene-graph [state scene-graph]
  (if (= scene-graph
         (:scene-graph state))
    state
    (-> state
        (assoc :containing-roots (scene-graph/containing-roots scene-graph)
               :scene-graph scene-graph)
        (update-nodes-under-mouse)
        (send-mouse-over-events-and-update-state))))

;; dynamic state

(def ^:dynamic state-atom)

(defn state-bindings []
  {#'state-atom (atom (initialize-state))})

(defn handle-mouse-event! [event]
  (swap! state-atom
         handle-mouse-event event))

(defn handle-new-scene-graph! [scene-graph]
  (swap! state-atom
         handle-new-scene-graph scene-graph))
