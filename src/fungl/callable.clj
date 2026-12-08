(ns fungl.callable
  (:require [clojure.test :refer [deftest is]]
            [fungl.hierarchical-identity-cache :as hierarchical-identity-cache]))

(defn- invoke
  [function arguments]
  (case (count arguments)
    0 (function)
    1 (function (nth arguments 0))
    2 (function (nth arguments 0) (nth arguments 1))
    3 (function (nth arguments 0) (nth arguments 1) (nth arguments 2))
    4 (function (nth arguments 0) (nth arguments 1) (nth arguments 2) (nth arguments 3))
    (apply function arguments)))

(defn- invoke-with-vector
  [callable arguments]
  (let [function (nth callable 0)
        fixed-count (dec (count callable))]
    (case fixed-count
      0 (invoke function arguments)
      1 (let [first-argument (nth callable 1)]
          (case (count arguments)
            0 (function first-argument)
            1 (function first-argument (nth arguments 0))
            2 (function first-argument (nth arguments 0) (nth arguments 1))
            3 (function first-argument (nth arguments 0) (nth arguments 1) (nth arguments 2))
            (apply function (concat (rest callable) arguments))))
      2 (let [first-argument (nth callable 1)
              second-argument (nth callable 2)]
          (case (count arguments)
            0 (function first-argument second-argument)
            1 (function first-argument second-argument (nth arguments 0))
            2 (function first-argument second-argument (nth arguments 0) (nth arguments 1))
            3 (function first-argument second-argument (nth arguments 0) (nth arguments 1) (nth arguments 2))
            (apply function (concat (rest callable) arguments))))
      3 (let [first-argument (nth callable 1)
              second-argument (nth callable 2)
              third-argument (nth callable 3)]
          (case (count arguments)
            0 (function first-argument second-argument third-argument)
            1 (function first-argument second-argument third-argument (nth arguments 0))
            2 (function first-argument second-argument third-argument (nth arguments 0) (nth arguments 1))
            3 (function first-argument second-argument third-argument (nth arguments 0) (nth arguments 1) (nth arguments 2))
            (apply function (concat (rest callable) arguments))))
      (apply function (concat (rest callable) arguments)))))

(defn call [callable & arguments]
  (if (vector? callable)
    (invoke-with-vector callable arguments)
    (when (fn? callable)
      (invoke callable arguments))))

(defn call-with-hierarchical-identity-cache [cache-atom path number-of-identity-arguments callable & arguments]
  (cond (vector? callable)
        (apply hierarchical-identity-cache/call-with-cache
               cache-atom
               path
               number-of-identity-arguments
               (first callable)
               (concat (rest callable)
                       arguments))

        (fn? callable)
        (apply hierarchical-identity-cache/call-with-cache
               cache-atom
               path
               number-of-identity-arguments
               callable
               arguments)))

(defn call-arguments-first [callable & arguments]
  (cond (vector? callable)
        (apply (first callable)
               (concat arguments
                       (rest callable)))

        (fn? callable)
        (apply callable arguments)))

(defn callable? [value]
  (or (fn? value)
      (and (var? value)
           (fn? @value))
      (and (vector? value)
           (or (fn? (first value))
               (and (var? (first value))
                    (fn? @(first value)))))))

(deftest test-callable?
  (is (callable? inc))
  (is (callable? #'inc))
  (is (callable? [inc]))
  (is (callable? [#'inc]))

  (is (not (callable? [1]))))

(deftest test-call-fast-paths
  (is (= 3 (call + 1 2)))
  (is (= 6 (call [* 2] 3)))
  (is (= 5 (call [inc 4])))
  (is (= 6 (call [+ 1 2] 3)))
  (is (= 10 (call [* 2 5])))
  (is (= 10 (call [* 2] 5))))

(defn function [callable]
  (if (vector? callable)
    (first callable)
    callable))
