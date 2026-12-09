(ns flow-gl.gui.scene-graph
  (:require [clojure.spec.alpha :as spec]
            [clojure.test :as test :refer [deftest is testing]]
            [fungl.cache :as cache]
            [medley.core :as medley]
            [logga.core :as logga]
            [fungl.dependable-atom :as dependable-atom]))

(def ^:dynamic current-scene-graph-atom)

(defn state-bindings []
  {#'current-scene-graph-atom (dependable-atom/atom nil)})

#_(defprotocol Node
    (children [this]))

#_(extend Object
    Node {::children (fn [this] (::children this))})

(spec/def ::coordinate number?)
(spec/def ::x ::coordinate)
(spec/def ::y ::coordinate)
(spec/def ::z ::coordinate)
(spec/def ::width number?)
(spec/def ::height number?)
(spec/def ::children (spec/* ::node))

(spec/def ::node (spec/keys :req-un []
                            :opt-un [::x ::y ::z ::children]))

(spec/def ::layouted-children (spec/* ::layouted-node))
(spec/def ::layouted-node (spec/merge ::node
                                      (spec/keys :req-un [::width ::height]
                                                 :opt-un [::layouted-children])))


#_(spec/explain ::node {::x 1 ::y 1})

(defn leaf-nodes
  "Returns leave nodes in depth first and ascending z order with global x and y coordinates"
  ([node]
   ;; note that sort-by is stable, nodes with equal z preserve their ordering
   (sort-by :z (leaf-nodes node 0 0 0 [])))

  ([node parent-x parent-y parent-z leaves]

   (let [node (if (:node node)
                (cond-> (:node node)
                  (:x node) (assoc :x (:x node))
                  (:y node) (assoc :y (:y node))
                  (:z node) (assoc :z (:z node))
                  (:width node) (assoc :width (:width node))
                  (:height node) (assoc :height (:height node)))
                node)
         x (+ parent-x (or (:x node)
                           0))
         y (+ parent-y (or (:y node)
                           0))
         z (+ parent-z (or (:z node)
                           0))]
     (if (:children node)
       (loop [leaves leaves
              children (:children node)]
         (if-let [child (first children)]
           (recur (leaf-nodes child x y z leaves)
                  (rest children))
           leaves))
       (conj leaves
             (assoc node
                    :x x
                    :y y
                    :z z))))))

(spec/fdef leaf-nodes
  :args (spec/or :one (spec/cat :node ::node)
                 :two (spec/cat :node ::node
                                :parent-x ::coordinate
                                :parent-y ::coordinate
                                :parent-z ::coordinate
                                :leaves (spec/coll-of ::node))))

(test/deftest leaf-nodes-test
  (is (= '({:x 10, :y 15, :expected-position 1, :z 0}
           {:x 5, :y 10, :expected-position 2, :z 0}
           {:x 5, :y 10, :expected-position 3, :z 0}
           {:x 15, :y 20, :expected-position 4, :z 10}
           {:x 15, :y 20, :expected-position 5, :z 10})
         (leaf-nodes {:y 5 :x 0 :children [{:x 5 :y 5 :children [{:x 5 :y 5 :expected-position 1}
                                                                 {:x 5 :y 5 :z 10 :children [{:x 5 :y 5 :expected-position 4}
                                                                                             {:x 5 :y 5 :expected-position 5}]}]}
                                           {:x 5 :y 5 :expected-position 2}
                                           {:x 5 :y 5 :expected-position 3}]})))

  (is (= '({:x 10, :y 15, :expected-position 1, :z 0}
           {:x 5, :y 10, :expected-position 2, :z 0}
           {:x 5, :y 10, :expected-position 3, :z 0}
           {:x 15, :y 20, :expected-position 4, :z 10}
           {:x 15, :y 20, :expected-position 5, :z 10})
         (leaf-nodes {:y 5 :x 0 :children [{:x 5 :y 5 :children [{:node {:expected-position 1}
                                                                  :x 5 :y 5}
                                                                 {:x 5 :y 5 :z 10 :children [{:x 5 :y 5 :expected-position 4}
                                                                                             {:x 5 :y 5 :expected-position 5}]}]}
                                           {:x 5 :y 5 :expected-position 2}
                                           {:x 5 :y 5 :expected-position 3}]}))))



(defn flatten
  ([node]
   (cache/call! flatten node 0 0 0 0 []))

  ([node parent-x parent-y parent-z parent-focus-depth nodes]
   (let [x (+ parent-x (:x node))
         y (+ parent-y (:y node))
         z (+ parent-z (or (:z node)
                           0))
         focus-depth (+ parent-focus-depth
                        (if (:can-gain-focus? node)
                          1 0))
         nodes (conj nodes
                     (-> (assoc node
                                :x x
                                :y y
                                :z z
                                :focus-depth focus-depth)
                         #_(dissoc :children)))]
     (if (:children node)
       (loop [nodes nodes
              children (:children node)]
         (if-let [child (first children)]
           (recur (cache/call! flatten child x y z focus-depth nodes)
                  (rest children))
           nodes))
       nodes))))


(test/deftest flatten-test
  (is (= '({:y 5, :x 0, :id 1, :z 0, :focus-depth 0}
           {:x 5, :y 10, :id 2, :can-gain-focus? true, :z 0, :focus-depth 1}
           {:x 10, :y 15, :expected-position 1, :z 0, :focus-depth 1}
           {:x 10, :y 15, :z 10, :id 3, :focus-depth 1}
           {:x 15, :y 20, :expected-position 4, :can-gain-focus? true, :z 10, :focus-depth 2}
           {:x 15, :y 20, :expected-position 5, :z 10, :focus-depth 1}
           {:x 5, :y 10, :expected-position 2, :z 0, :focus-depth 0}
           {:x 5, :y 10, :expected-position 3, :z 0, :focus-depth 0})
         (map #(dissoc % :children)
              (flatten {:y 5 :x 0 :id 1 :children [{:x 5 :y 5 :id 2  :can-gain-focus? true
                                                    :children [{:x 5 :y 5 :expected-position 1}
                                                               {:x 5 :y 5 :z 10 :id 3 :children [{:x 5 :y 5 :expected-position 4 :can-gain-focus? true}
                                                                                                 {:x 5 :y 5 :expected-position 5}]}]}
                                                   {:x 5 :y 5 :expected-position 2}
                                                   {:x 5 :y 5 :expected-position 3}]})))))

(defn enumerate-nodes [node]
  (loop [nodes-left [node]
         nodes []]
    (if-let [node (first nodes-left)]
      (recur (concat (rest nodes-left) (:children node))
             (conj nodes node))
      nodes)))


(test/deftest enumerate-nodes-test
  (is (= '({:id 1} {:id 2} {:id 3} {:id 4})
         (map #(dissoc % :children)
              (enumerate-nodes {:children [{:children [{:id 3}
                                                       {:id 4}]
                                            :id 2}]
                                :id 1})))))

(defn dimensions-in-coordinates? [node-x node-y node-width node-height x y]
  (and (>= x
           node-x)
       (<= x
           (+ node-x node-width))
       (>= y
           node-y)
       (<= y
           (+ node-y node-height))))

(defn in-coordinates? [node x y]
  (dimensions-in-coordinates? (:x node)
                              (:y node)
                              (:width node)
                              (:height node)
                              x
                              y))

(spec/fdef in-coordinates?
  :args (spec/cat :node ::layouted-node
                  :x ::coordinate
                  :y ::coordinate))

(defn hits? [node x y]
  (and (in-coordinates? node x y)
       (if-let [hit-test (:hit-test node)]
         (hit-test node
                   (- x (:x node))
                   (- y (:y node)))
         true)))

(defn intersects? [node-1 node-2]
  (not (or (< (+ (:x node-1)
                 (:width node-1))
              (:x node-2))
           (< (+ (:x node-2)
                 (:width node-2))
              (:x node-1))

           (< (+ (:y node-1)
                 (:height node-1))
              (:y node-2))
           (< (+ (:y node-2)
                 (:height node-2))
              (:y node-1)))))

(deftest intersects?-test
  (is (intersects? {:x 0 :y 0 :width 100 :height 100}
                   {:x 0 :y 0 :width 100 :height 100}))

  (is (intersects? {:x 0 :y 0 :width 100 :height 100}
                   {:x 10 :y 10 :width 100 :height 100}))

  (is (intersects? {:x 0 :y 0 :width 100 :height 100}
                   {:x -10 :y 10 :width 200 :height 100}))

  (is (not (intersects? {:x 0 :y 0 :width 100 :height 100}
                        {:x -100 :y 10 :width 10 :height 10}))))

(defn node-contains?
  "Does node-1 contain node-2?"
  [node-1 node-2]
  (and (<= (:x node-1)
           (:x node-2))
       (>= (+ (:x node-1)
              (:width node-1))
           (+ (:x node-2)
              (:width node-2)))

       (<= (:y node-1)
           (:y node-2))
       (>= (+ (:y node-1)
              (:height node-1))
           (+ (:y node-2)
              (:height node-2)))))

(deftest test-node-contains?
  (is (node-contains? {:x 1 :width 10 :y 1 :height 10}
                      {:x 1 :width 10 :y 1 :height 10}))

  (is (not (node-contains? {:x 1 :width 10 :y 1 :height 10}
                           {:x 1 :width 100 :y 1 :height 10}))))

(defn in-region? [x y width height node]
  (intersects? {:x 0 :y 0 :width width :height height}
               node))

(defn update-depth-first [scene-graph predicate function]
  (let [scene-graph (if-let [children (:children scene-graph)]
                      (update-in scene-graph
                                 [:children]
                                 (fn [children]
                                   (doall (map (fn [child]
                                                 (update-depth-first child predicate function))
                                               children))))
                      scene-graph)]
    (if (predicate scene-graph)
      (let [result (function scene-graph)]
        (spec/assert ::node result)
        result)
      scene-graph)))

(deftest update-depth-first-test
  (is (= '{:children
           ({:children
             ({:id 1, :apply true, :applied 1}
              {:id 2, :apply true, :applied 2}),
             :apply true,
             :id 5,
             :applied 3}
            {:id 3}
            {:id 4}),
           :apply true,
           :id 6,
           :applied 4}
         (update-depth-first {:children [{:children [{:id 1
                                                      :apply true}
                                                     {:id 2
                                                      :apply true}]
                                          :apply true
                                          :id 5}
                                         {:id 3}
                                         {:id 4}]
                              :apply true
                              :id 6}

                             :apply

                             (let [count (atom 0)]
                               (fn [node]
                                 (swap! count inc)
                                 (assoc node :applied @count)))))))

(defn parent-contains-child? [parent child]
  (and (<= 0 (:x child))
       (<= 0 (:y child))
       (>= (:width parent)
           (+ (:x child)
              (:width child)))
       (>= (:height parent)
           (+ (:y child)
              (:height child)))))

(deftest test-parent-contains-child?
  (is (parent-contains-child? {:x 1 :width 10 :y 1 :height 10}
                              {:x 0 :width 10 :y 0 :height 10}))

  (is (not (parent-contains-child? {:x 1 :width 10 :y 1 :height 10}
                                   {:x 1 :width 10 :y 1 :height 10}))))

(defn containing-roots
  ([node]
   (containing-roots node
                     [(assoc node
                             :global-x (:x node)
                             :global-y (:y node)
                             :global-z (or (:z node) 0))]
                     0
                     0
                     0))

  ([node roots parent-x parent-y parent-z]
   (let [node-global-x (+ parent-x (or (:x node)
                                       0))
         node-global-y (+ parent-y (or (:y node)
                                       0))
         node-global-z (+ parent-z (or (:z node)
                                       0))]
     (if (:children node)
       (loop [roots roots
              children (:children node)]
         (if-let [child (first children)]
           (recur (containing-roots child
                                    (if (parent-contains-child? node child)
                                      roots
                                      (conj roots
                                            (assoc child
                                                   :global-x (+ node-global-x
                                                                (:x child))
                                                   :global-y (+ node-global-y
                                                                (:y child))
                                                   :global-z (+ node-global-z
                                                                (or (:z child) 0)))))
                                    node-global-x
                                    node-global-y
                                    node-global-z)
                  (rest children))

           roots))
       roots))))

(deftest test-containing-roots
  (is (= [{:x 0,
           :y 0,
           :width 100,
           :height 100,
           :children
           [{:x 0, :y 0, :width 100, :height 100}
            {:x 0, :y 0, :width 100, :height 100}],
           :global-x 0,
           :global-y 0,
           :global-z 0}]

         (containing-roots {:x 0 :y 0 :width 100 :height 100
                            :children [{:x 0 :y 0 :width 100 :height 100}
                                       {:x 0 :y 0 :width 100 :height 100}]})))

  (is (= [{:x 10,
           :y 0,
           :width 100,
           :height 100,
           :children
           [{:x 5, :y 0, :width 1000, :height 100}
            {:x 0, :y 0, :width 100, :height 100}],
           :global-x 10,
           :global-y 0,
           :global-z 0}
          {:x 5, :y 0, :width 1000, :height 100, :global-x 15, :global-y 0, :global-z 0}]

         (containing-roots {:x 10 :y 0 :width 100 :height 100
                            :children [{:x 5 :y 0 :width 1000 :height 100}
                                       {:x 0 :y 0 :width 100 :height 100}]})))



  (is (= [{:x 10,
           :y 0,
           :width 100,
           :height 100,
           :children
           [{:x 5,
             :y 0,
             :width 1000,
             :height 100,
             :children [{:x 10, :y 10, :width 100, :height 1000}]}
            {:x 0, :y 0, :width 100, :height 100}],
           :global-x 10,
           :global-y 0,
           :global-z 0}
          {:x 5,
           :y 0,
           :width 1000,
           :height 100,
           :children [{:x 10, :y 10, :width 100, :height 1000}],
           :global-x 15,
           :global-y 0,
           :global-z 0}
          {:x 10, :y 10, :width 100, :height 1000, :global-x 25, :global-y 10, :global-z 0}]

         (containing-roots {:x 10 :y 0 :width 100 :height 100
                            :children [{:x 5 :y 0 :width 1000 :height 100
                                        :children [{:x 10 :y 10 :width 100 :height 1000}]}
                                       {:x 0 :y 0 :width 100 :height 100}]}))))

(defn find-first [predicate scene-graph]
  (if (predicate scene-graph)
    scene-graph
    (loop [children (:children scene-graph)]
      (when-let [child (first children)]
        (or (find-first predicate child)
            (recur (rest children)))))))

(deftest test-find-first
  (is (= {:id 1}
         (find-first #(= 1 (:id %))
                     {:children [{:children [{:id 1}
                                             {:id 2}]
                                  :id 5}
                                 {:id 3}
                                 {:id 4}]
                      :id 6})))

  (is (= nil
         (find-first (constantly false)
                     {:children [{:children [{:id 1}
                                             {:id 2}]
                                  :id 5}
                                 {:id 3}
                                 {:id 4}]
                      :id 6})))

  (is (= {:children [{:children [{:id 1}
                                 {:id 2}]
                      :id 5}
                     {:id 3}
                     {:id 4}]
          :id 6}
         (find-first #(= 6 (:id %))
                     {:children [{:children [{:id 1}
                                             {:id 2}]
                                  :id 5}
                                 {:id 3}
                                 {:id 4}]
                      :id 6}))))


(defn find-first-child [predicate scene-graph]
  (loop [children (:children scene-graph)]
    (when-let [child (first children)]
      (or (find-first predicate child)
          (recur (rest children))))))

(deftest test-find-first-child
  (is (= {:id 1}
         (find-first-child #(= 1 (:id %))
                           {:children [{:id 1}]
                            :id 1}))))

(defn find-first-child-breath-first [predicate scene-graph]
  (or (some (fn [child]
              (when (predicate child)
                child))
            (:children scene-graph))
      (some (partial find-first-child-breath-first predicate)
            (:children scene-graph))))

(defn find-first-breath-first [predicate scene-graph]
  (loop [queue (conj clojure.lang.PersistentQueue/EMPTY
                     scene-graph)]
    (if (empty? queue)
      nil
      (let [node (peek queue)]
        (if (predicate node)
          node
          (recur (into (pop queue)
                       (:children node))))))))

(deftest test-find-first-breath-first
  (is (= {:id 1}
         (find-first-breath-first #(= 1 (:id %))
                                  {:children [{:children [{:id 1}
                                                          {:id 2}]
                                               :id 5}
                                              {:id 3}
                                              {:id 4}]
                                   :id 6})))

  (is (= nil
         (find-first-breath-first (constantly false)
                                  {:children [{:children [{:id 1}
                                                          {:id 2}]
                                               :id 5}
                                              {:id 3}
                                              {:id 4}]
                                   :id 6})))

  (is (= {:id 4, :type :x}
         (find-first-breath-first #(= :x (:type %))
                                  {:children [{:children [{:id 1
                                                           :type :x}
                                                          {:id 2}]
                                               :id 3}
                                              {:id 4
                                               :type :x}]
                                   :id 5})))

  (is (= {:id 2, :type :x}
         (find-first-breath-first #(= :x (:type %))
                                  {:children [{:children [{:children [{:id 1
                                                                       :type :x}]}]}
                                              {:children [{:id 2
                                                           :type :x}]}]})))

  (is (= {:id 2, :type :x}
         (find-first-breath-first #(= :x (:type %))
                                  {:children [{:children [{:id 2
                                                           :type :x}]}
                                              {:children [{:children [{:id 1
                                                                       :type :x}]}]}]}))))

(defn- path-to-first* [path predicate scene-graph]
  (if (predicate scene-graph)
    (conj path scene-graph)
    (loop [children (:children scene-graph)]
      (when-let [child (first children)]
        (or (path-to-first* (conj path scene-graph) predicate child)
            (recur (rest children)))))))

(defn path-to-first [predicate scene-graph]
  (path-to-first* [] predicate scene-graph))

(deftest test-path-to-first
  (is (= [{:children [{:children [{:id 1} {:id 2}], :id 5} {:id 3} {:id 4}],
           :id 6}
          {:children [{:id 1} {:id 2}], :id 5}
          {:id 2}]
         (path-to-first (comp #{2} :id)
                        {:children [{:children [{:id 1}
                                                {:id 2}]
                                     :id 5}
                                    {:id 3}
                                    {:id 4}]
                         :id 6}))))

(defn path-to [scene-graph node-id]
  (path-to-first (comp #{node-id}
                       :id)
                 scene-graph))

(defn id-to-local-id-path [id]
  (vec (remove #{:call} id)))

(deftest test-id-to-local-id-path
  (is (= [0 1]
         (id-to-local-id-path [0 :call 1])))

  (is (= []
         (id-to-local-id-path nil))))

(defn nodes-on-local-id-path [root-node local-id-path]
  (loop [nodes [root-node]
         local-ids local-id-path]
    (if-let [local-id (first local-ids)]
      (let [parent (last nodes)]
        (if-let [child (if (number? local-id)
                         (when (and (>= local-id 0)
                                    (< local-id
                                       (count (:children parent))))
                           (nth (:children parent)
                                local-id))
                         (medley/find-first #(= local-id (:local-id %))
                                            (:children parent)))]
          (recur (conj nodes child)
                 (rest local-ids))
          nodes))
      nodes)))

(deftest test-nodes-on-local-id-path
  (is (= [{:id []}]
         (nodes-on-local-id-path {:id []}
                                 [])))

  (is (= [{:id []}]
         (nodes-on-local-id-path {:id []}
                                 [0])))

  (is (= [{:id []
           :children [{:type :child}]}
          {:type :child}]
         (nodes-on-local-id-path {:id []
                                  :children [{:type :child}]}
                                 [0])))

  (is (= [{:id []
           :children [{:type :child}]}]
         (nodes-on-local-id-path {:id []
                                  :children [{:type :child}]}
                                 [10])))

  (is (= [{:id [],
           :children
           [{:local-id :a
             :children [{:id [:a 0]}]}
            {:local-id :b
             :children [{:id [:b 0]}]}]}
          {:local-id :b, :children [{:id [:b 0]}]}
          {:id [:b 0]}]
         (nodes-on-local-id-path {:id []
                                  :children [{:local-id :a
                                              :children [{:id [:a 0]}]}
                                             {:local-id :b
                                              :children [{:id [:b 0]}]}]}
                                 [:b 0]))))

(defn interval-intersection [start-a length-a start-b length-b]
  (max 0 (- (min (+ start-a length-a) (+ start-b length-b))
            (max start-a start-b))))

(deftest test-interval-intersection
  (testing "overlapping intervals"
    (is (= 2 (interval-intersection 0 5 3 5)))
    (is (= 5 (interval-intersection 0 5 0 5))))
  (testing "touching intervals have no overlap"
    (is (= 0 (interval-intersection 0 5 5 5))))
  (testing "disjoint intervals"
    (is (= 0 (interval-intersection 0 5 10 5))))
  (testing "one interval contained in the other"
    (is (= 2 (interval-intersection 0 10 4 2)))))

(defn rectangle-intersection
  "Calculates the intersection of two rectangles. Each rectangle is a map
   with keys :x, :y, :width and :height, where (:x, :y) is the corner of the
   rectangle. Returns the intersection rectangle as a map with the same keys,
   or nil when the rectangles do not overlap."
  [rectangle-a rectangle-b]
  (let [overlap-width (interval-intersection (:x rectangle-a) (:width rectangle-a)
                                            (:x rectangle-b) (:width rectangle-b))
        overlap-height (interval-intersection (:y rectangle-a) (:height rectangle-a)
                                             (:y rectangle-b) (:height rectangle-b))]
    (when (and (pos? overlap-width) (pos? overlap-height))
      {:x (max (:x rectangle-a) (:x rectangle-b))
       :y (max (:y rectangle-a) (:y rectangle-b))
       :width overlap-width
       :height overlap-height})))

(deftest test-rectangle-intersection
  (testing "partially overlapping rectangles"
    (is (= {:x 2 :y 2 :width 3 :height 3}
           (rectangle-intersection {:x 0 :y 0 :width 5 :height 5}
                                   {:x 2 :y 2 :width 5 :height 5}))))
  (testing "identical rectangles"
    (is (= {:x 0 :y 0 :width 5 :height 5}
           (rectangle-intersection {:x 0 :y 0 :width 5 :height 5}
                                   {:x 0 :y 0 :width 5 :height 5}))))
  (testing "rectangle contained in another"
    (is (= {:x 2 :y 2 :width 1 :height 1}
           (rectangle-intersection {:x 0 :y 0 :width 10 :height 10}
                                   {:x 2 :y 2 :width 1 :height 1}))))

  (testing "order does not matter"
    (is (= {:x 5, :y 5, :width 5, :height 5}
           (rectangle-intersection {:x 0 :y 0 :width 10 :height 10}
                                   {:x 5 :y 5 :width 10 :height 10})))

    (is (= {:x 5, :y 5, :width 5, :height 5}
           (rectangle-intersection {:x 5 :y 5 :width 10 :height 10}
                                   {:x 0 :y 0 :width 10 :height 10}))))

  (testing "touching rectangles do not intersect"
    (is (nil? (rectangle-intersection {:x 0 :y 0 :width 5 :height 5}
                                      {:x 5 :y 0 :width 5 :height 5}))))
  (testing "disjoint rectangles"
    (is (nil? (rectangle-intersection {:x 0 :y 0 :width 5 :height 5}
                                      {:x 10 :y 10 :width 5 :height 5}))))
  (testing "overlap on one axis only"
    (is (nil? (rectangle-intersection {:x 0 :y 0 :width 5 :height 5}
                                      {:x 2 :y 10 :width 5 :height 5})))))

(defn above? [below above]
  (> (:y below)
     (:y above)))

(defn horizontal-distance [node-1 node-2]
  (Math/abs (- (:x node-1)
               (:x node-2))))

(defn next-above [reference-node nodes]
  (first (->> nodes
              (filter (partial above? reference-node))
              (sort-by (fn [node]
                         [(- (:y reference-node))
                          (horizontal-distance reference-node node)]))
              (reverse))))

(defn below? [above below]
  (> (:y below)
     (:y above)))

(defn next-below [reference-node nodes]
  (first (->> nodes
              (filter (partial below? reference-node))
              (sort-by (fn [node]
                         [(:y reference-node)
                          (horizontal-distance reference-node node)])))))

(defn map-nodes [function scene-graph & [{:keys [descend?] :as options :or {descend? (constantly true)}}]]
  (let [result (function scene-graph)]
    (if-some [children (or (:children scene-graph)
                           (when-some [child-node (:node scene-graph)]
                             [child-node]))]
      (if (descend? scene-graph)
        (cond (some? (:children scene-graph))
              (assoc result
                     :children
                     (doall (map (fn [child]
                                   (map-nodes function
                                              child
                                              options))
                                 children)))
              (some? (:node scene-graph))
              (assoc result
                     :node
                     (map-nodes function
                                (first children)
                                options))

              :else
              result)
        result)
      result)))


(def left-edge :x)

(def top-edge :y)

(defn right-edge [node]
  (+ (:x node)
     (:width node)))

(defn bottom-edge [node]
  (+ (:y node)
     (:height node)))

(defn horizontal-center [node]
  (+ (:x node)
     (/ (:width node)
        2)))

(defn vertical-center [node]
  (+ (:y node)
     (/ (:height node)
        2)))

(defn intersects-in-one-dimension? [min-1 max-1 min-2 max-2]
  (not (or (<= max-1
               min-2)
           (<= max-2
               min-1))))

(deftest test-intersects-in-one-dimension?
  (is (intersects-in-one-dimension? 2 5 1 3))
  (is (intersects-in-one-dimension? 2 5 3 4))
  (is (intersects-in-one-dimension? 2 5 4 6))
  (is (intersects-in-one-dimension? 2 5 1 6))
  (is (not (intersects-in-one-dimension? 2 5 0 2)))
  (is (not (intersects-in-one-dimension? 2 5 5 6)))
  (is (not (intersects-in-one-dimension? 2 5 0 1)))
  (is (not (intersects-in-one-dimension? 2 5 6 7))))

(defn closest-on-one-half-dimension-2 [minimum maximum orthogonal-center distance-to-reference-node reference-node nodes]
  (let [closest-node (first (sort-by distance-to-reference-node
                                     nodes))
        row-nodes (filter (fn [node]
                            (intersects-in-one-dimension? (minimum closest-node)
                                                          (maximum closest-node)

                                                          (minimum node)
                                                          (maximum node)))
                          nodes)
        row-nodes-on-the-same-focus-depth (filter (fn [node]
                                                    (= (:focus-depth reference-node)
                                                       (:focus-depth node)))
                                                  row-nodes)]
    (first (sort-by (fn [node]
                      [(Math/abs (- (orthogonal-center reference-node)
                                    (orthogonal-center node)))
                       (distance-to-reference-node node)])
                    (if (empty? row-nodes-on-the-same-focus-depth)
                      row-nodes
                      row-nodes-on-the-same-focus-depth)))))

(defn closest-on-one-half-dimension-3 [minimum maximum distance-to-reference-node reference-node nodes]
  (let [closest-node (first (sort-by distance-to-reference-node
                                     nodes))
        row-nodes (filter (fn [node]
                            (intersects-in-one-dimension?  (minimum closest-node)
                                                           (maximum closest-node)

                                                           (minimum node)
                                                           (maximum node)))
                          nodes)
        row-nodes-on-the-same-focus-depth (filter (fn [node]
                                                    (= (:focus-depth reference-node)
                                                       (:focus-depth node)))
                                                  row-nodes)]
    (first (sort-by distance-to-reference-node
                    (if (empty? row-nodes-on-the-same-focus-depth)
                      row-nodes
                      row-nodes-on-the-same-focus-depth)))))


(defn find-by-id [id nodes]
  (medley/find-first #(= id (:id %))
                     nodes))

(defn closest-node-up [reference-node nodes]
  (closest-on-one-half-dimension-2 top-edge
                                   bottom-edge
                                   horizontal-center
                                   (fn distance-to-reference-node [node]
                                     (Math/abs (- (top-edge reference-node)
                                                  (bottom-edge node))))
                                   reference-node
                                   (filter (fn [node]
                                             (<= (bottom-edge node)
                                                 (top-edge reference-node)))
                                           nodes)))

(defn closest-node-down [reference-node nodes]
  (closest-on-one-half-dimension-2 top-edge
                                   bottom-edge
                                   horizontal-center
                                   (fn distance-to-reference-node [node]
                                     (Math/abs (- (top-edge node)
                                                  (bottom-edge reference-node))))
                                   reference-node
                                   (filter (fn [node]
                                             (>= (top-edge node)
                                                 (bottom-edge reference-node)))
                                           nodes)))

(defn intersects-vertically? [node-1 node-2]
  (intersects-in-one-dimension? (left-edge node-1)
                                (right-edge node-1)

                                (left-edge node-2)
                                (right-edge node-2)))

(defn closest-node-directly-down [reference-node nodes]
  (closest-on-one-half-dimension-3 top-edge
                                   bottom-edge
                                   (fn distance-to-reference-node [node]
                                     (Math/abs (- (top-edge reference-node)
                                                  (bottom-edge node))))
                                   reference-node
                                   (filter (fn [node]
                                             (and (intersects-vertically? reference-node node)
                                                  (>= (top-edge node)
                                                      (bottom-edge reference-node))))
                                           nodes)))

(defn closest-node-directly-up [reference-node nodes]
  (closest-on-one-half-dimension-3 top-edge
                                   bottom-edge
                                   (fn distance-to-reference-node [node]
                                     (Math/abs (- (top-edge reference-node)
                                                  (bottom-edge node))))
                                   reference-node
                                   (filter (fn [node]
                                             (and (intersects-vertically? reference-node node)
                                                  (<= (bottom-edge node)
                                                      (top-edge reference-node))))
                                           nodes)))


(defn closest-node-left [reference-node nodes]
  (closest-on-one-half-dimension-2 left-edge
                                   right-edge
                                   vertical-center
                                   (fn distance-to-reference-node [node]
                                     (Math/abs (- (left-edge reference-node)
                                                  (right-edge node))))
                                   reference-node
                                   (filter (fn [node]
                                             (<= (right-edge node)
                                                 (left-edge reference-node)))
                                           nodes)))

(defn closest-node-right [reference-node nodes]
  (closest-on-one-half-dimension-2 left-edge
                                   right-edge
                                   vertical-center
                                   (fn distance-to-reference-node [node]
                                     (Math/abs (- (left-edge node)
                                                  (right-edge reference-node))))
                                   reference-node
                                   (filter (fn [node]
                                             (<= (right-edge reference-node)
                                                 (left-edge node)))
                                           nodes)))


(defn intersects-horizontally? [node-1 node-2]
  (intersects-in-one-dimension? (top-edge node-1)
                                (bottom-edge node-1)

                                (top-edge node-2)
                                (bottom-edge node-2)))

(defn closest-node-directly-left [reference-node nodes]
  (closest-node-left reference-node
                     (filter (partial intersects-horizontally? reference-node)
                             nodes)))

(defn closest-node-directly-right [reference-node nodes]
  (closest-node-right reference-node
                      (filter (partial intersects-horizontally? reference-node)
                              nodes)))

(defn bounding-box [nodes]
  (if (empty? nodes)
    {:x 0
     :y 0
     :width 0
     :height 0}
    (let [min-x (apply min (map :x nodes))
          min-y (apply min (map :y nodes))]
      {:x min-x
       :y min-y
       :width (- (apply max (map #(+ (:x %)
                                     (:width %))
                                 nodes))
                 min-x)
       :height (- (apply max (map #(+ (:y %)
                                      (:height %))
                                  nodes))
                  min-y)})))

(defn select-node-keys [keys scene-graph]
  (map-nodes #(select-keys % keys)
             scene-graph))

(deftest test-select-node-keys
  (is (= '{:node {:a 1, :children ({:a 2})}}
         (select-node-keys [:a]
                           {:node {:a 1
                                   :children [{:a 2}]}}))))

(defn dissoc-node-keys [keys scene-graph]
  (map-nodes #(apply dissoc % keys)
             scene-graph))

(deftest test-dissoc-node-keys
  (is (= '{:node {:b 2, :children ({:b 3})}}
         (dissoc-node-keys [:a]
                           {:node {:a 1
                                   :b 2
                                   :children [{:a 2 :b 3}]}}))))

(defn print-scene-graph
  "use with select-node-keys"
  ([scene-graph]
   (print-scene-graph 0 scene-graph))

  ([level scene-graph]
   (println (str (apply str (repeat (* level 2) " "))
                 (pr-str (dissoc scene-graph
                                 :children
                                 :node))))

   (run! (partial print-scene-graph (inc level))
         (or (:children scene-graph)
             (when-some [child-node (:node scene-graph)]
               [child-node])))))

(defn nodes-in-view [width height leaf-nodes]
  (filter (fn [node]
            (intersects? {:x 0 :y 0 :width width :height height}
                         node))
          leaf-nodes))

(defn nodes-in-view-2 [view nodes]
  (filter (fn [node]
            (intersects? view
                         node))
          nodes))

(defn scene-graph-nodes-in-view [scene-graph width height]
  (nodes-in-view width height
                 (cache/call! leaf-nodes scene-graph)))

(defn transpose [x y node]
  (-> node
      (update :x #(+ % x))
      (update :y #(+ % y))))

(defn clip [clipped clipper]
  (let [clipped-x (max (:x clipped)
                       (:x clipper))
        clipped-y (max (:y clipped)
                       (:y clipper))]
    (assoc clipped
           :x clipped-x
           :y clipped-y
           :width (min (:width clipped)
                       (max 0
                            (- (+ (:x clipper)
                                  (:width clipper))
                               clipped-x)))

           :height (min (:height clipped)
                        (max 0
                             (- (+ (:y clipper)
                                   (:height clipper))
                                clipped-y))))))

(deftest test-clip
  (is (= {:x 10, :y 10, :width 100, :height 50}
         (clip {:x 0 :y 0 :width 100 :height 100}
               {:x 10 :y 10 :width 150 :height 50})))

  (is (= {:x 0, :y 0, :width 90, :height 90}
         (clip {:x -10 :y -10 :width 100 :height 100}
               {:x 0 :y 0 :width 100 :height 100})))

  (is (= {:x 0, :y 0, :width 90, :height 90}
         (clip {:x 490, :y 100, :width 100.0, :height 100.0}
               {:x 0, :y 0, :width 500, :height 500})))

  )

(defn get-in-path [scene-graph path]
  (loop [path path
         scene-graph scene-graph]
    (if (empty? path)
      scene-graph
      (let [step (first path)]
        (recur (rest path)
               (if (integer? step)
                 (when (and (:children scene-graph)
                            (< step (count (:children scene-graph))))
                   (nth (:children scene-graph)
                        step))
                 (medley/find-first #(= step (:local-id %))
                                    (:children scene-graph))))))))
