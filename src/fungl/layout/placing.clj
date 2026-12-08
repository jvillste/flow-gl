(ns fungl.layout.placing
  (:require
   clojure.data
   [clojure.test :refer [deftest is testing]]
   [fungl.hierarchical-identity-cache :as hierarchical-identity-cache]
   [fungl.view-compiler :as view-compiler]))

(defn uncached-set-child-size [child width height]
  (assoc child
         :width width
         :height height))

(defn set-child-size [child width height]
  (if (and (some? width)
           (some? height)
           (= width (:width child))
           (= height (:height child)))
    child
    (hierarchical-identity-cache/call-with-cache view-compiler/compile-node-cache-atom
                                                 (:compilation-path child)
                                                 1
                                                 uncached-set-child-size
                                                 child
                                                 width
                                                 height)))

(defn uncached-place-child [child x y width height]
  (let [unplaced-child (set-child-size child
                                       width
                                       height)]
    (assoc unplaced-child
           :x x
           :y y
           :unplaced-node unplaced-child)))

(defn place-child [child x y width height]
  (hierarchical-identity-cache/call-with-cache view-compiler/compile-node-cache-atom
                                               (:compilation-path child)
                                               1
                                               uncached-place-child
                                               child
                                               x
                                               y
                                               width
                                               height))

(defn place-children-at-current-positions
  "Places children at their existing x/y positions without first allocating a
  separate placements vector."
  [children]
  (let [result (transient [])]
    (doseq [child children]
      (let [unplaced-child (set-child-size child
                                           (:width child)
                                           (:height child))]
        (conj! result
               (assoc unplaced-child
                      :x (or (:x child) 0)
                      :y (or (:y child) 0)
                      :unplaced-node unplaced-child))))
    (persistent! result)))

(defn place-children
  "Places each child at the corresponding [x y] in placements. The
  children are expected to be a vector of sized nodes."
  [children placements]
  (let [result (transient [])]
    (dotimes [index (count children)]
      (let [child (nth children index)
            [x y] (nth placements index)
            unplaced-child (set-child-size child
                                           (:width child)
                                           (:height child))]
        (conj! result
               (assoc unplaced-child
                      :x x
                      :y y
                      :unplaced-node unplaced-child))))
    (persistent! result)))

(deftest test-set-child-size-fast-path
  (let [child {:compilation-path [:a]
               :width 10
               :height 5}]
    (is (identical? child (set-child-size child 10 5)))))

(deftest test-place-children
  (let [children [{:compilation-path [:a] :width 10 :height 5}
                  {:compilation-path [:b] :width 20 :height 6}]
        [first-child second-child] (place-children children [[1 2] [3 4]])]
    (is (= [1 2] [(:x first-child) (:y first-child)]))
    (is (= [3 4] [(:x second-child) (:y second-child)]))
    (is (identical? (first children) (:unplaced-node first-child)))
    (is (identical? (second children) (:unplaced-node second-child)))
    (is (= 10 (:width first-child)))
    (is (= 20 (:width second-child)))))

(deftest test-place-children-at-current-positions
  (let [children [{:compilation-path [:a] :x 1 :y 2 :width 10 :height 5}
                  {:compilation-path [:b] :x 3 :y 4 :width 20 :height 6}]
        [first-child second-child] (place-children-at-current-positions children)]
    (is (= [1 2] [(:x first-child) (:y first-child)]))
    (is (= [3 4] [(:x second-child) (:y second-child)]))
    (is (identical? (first children) (:unplaced-node first-child)))
    (is (identical? (second children) (:unplaced-node second-child)))))
