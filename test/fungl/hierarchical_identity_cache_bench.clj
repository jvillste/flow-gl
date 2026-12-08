(ns fungl.hierarchical-identity-cache-bench
  "Benchmark for fungl.hierarchical-identity-cache.

  Run with:
    lein test :only fungl.hierarchical-identity-cache-bench/benchmark-hierarchical-identity-cache"
  (:require
   [clojure.test :refer [deftest is]]
   [fungl.hierarchical-identity-cache :as cache]))

(defn benchmark-cache
  [path-count frame-count]
  (let [cache-atom (cache/create-cache-atom "benchmark")
        function (fn [value] value)
        checksum (atom 0)
        start-nanoseconds (System/nanoTime)]
    (binding [cache/maximum-number-of-cycles-without-removing-unused-keys 10]
      (dotimes [_ frame-count]
        (cache/with-cache-cleanup cache-atom
          (dotimes [path-index path-count]
            (swap! checksum +
                   (cache/call-with-cache cache-atom
                                          [:view-call 0 :child path-index]
                                          0
                                          function
                                          path-index))))))
    (let [elapsed-nanoseconds (- (System/nanoTime) start-nanoseconds)
          operation-count (* path-count frame-count)]
      {:path-count path-count
       :frame-count frame-count
       :operation-count operation-count
       :elapsed-milliseconds (/ (double elapsed-nanoseconds) 1000000.0)
       :nanoseconds-per-operation (/ (double elapsed-nanoseconds)
                                     (double operation-count))
       :checksum @checksum
       :mapping-count (:mapping-count (cache/statistics cache-atom))})))

(deftest benchmark-hierarchical-identity-cache
  (let [{:keys [path-count frame-count operation-count
                elapsed-milliseconds nanoseconds-per-operation
                checksum mapping-count]} (benchmark-cache 1000 50)]
    (println "hierarchical-identity-cache benchmark"
             {:paths path-count
              :frames frame-count
              :operations operation-count
              :elapsed-ms elapsed-milliseconds
              :ns-per-operation nanoseconds-per-operation
              :checksum checksum
              :mapping-count mapping-count})
    (is (pos? operation-count))
    (is (pos? nanoseconds-per-operation))))
