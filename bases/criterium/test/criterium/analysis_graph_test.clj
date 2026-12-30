(ns criterium.analysis-graph-test
  (:require
   [clojure.string :as str]
   [clojure.test :refer [deftest is testing]]
   [criterium.analyse-test :refer [metrics-samples]]
   [criterium.analyse.digest-samples-test :refer [digest-samples]]
   [criterium.analysis-graph :as analysis-graph]
   [criterium.benchmark :as benchmark]))

(def observations {[:elapsed-time] (vec (range 1 101))})

(defn- analyse
  "Run the real analyses of plan on samples."
  [plan samples]
  ((benchmark/->analyse plan) {:samples samples}))

(defn- node-ids
  "The kind and identity of each node."
  [graph]
  (mapv (juxt :kind :identity) (:nodes graph)))

(defn- structure
  "The parts of a graph that no option can change."
  [graph]
  {:nodes (node-ids graph)
   :edges (:edges graph)})

(defn- label
  "The label text of the node with this identity."
  [graph identity]
  (->> (:nodes graph)
       (filter #(= identity (:identity %)))
       first
       :lines
       (str/join "\n")))

(deftest arguments-test
  ;; The caller must learn of a bad argument before any work, and the options
  ;; must not change the structure of the graph.
  (testing "graph"
    (testing "rejects a bad argument and names it"
      (doseq [[data options expected]
              [[nil {} {:data nil}]
               [[] {} {:data []}]
               [{} [:detail] {:options [:detail]}]
               [{} {:details :detailed} {:option :details}]
               [{} {:detail :full} {:option :detail :value :full}]
               [{} {:detail nil} {:option :detail :value nil}]
               [{} {:summaries? :yes} {:option :summaries? :value :yes}]]]
        (testing (pr-str data options)
          (let [thrown (try
                         (analysis-graph/graph data options)
                         nil
                         (catch clojure.lang.ExceptionInfo e e))]
            (is (some? thrown))
            (is (= expected
                   (select-keys (ex-data thrown) (keys expected))))))))
    (testing "has the same nodes and edges for all options"
      (let [data (analyse [:quantiles :outliers :stats]
                          (metrics-samples observations 1))
            expected (structure (analysis-graph/graph data))]
        (is (seq (:nodes expected)))
        (doseq [detail [:detailed :differences]
                summaries? [false true]
                :let [options {:detail detail :summaries? summaries?}]]
          (testing (pr-str options)
            (is (= expected
                   (structure (analysis-graph/graph data options))))))))))

(deftest shown-entry-test
  ;; Only the starting entries and the entries with provenance are analyses.
  ;; Other data, such as viewer output, must not appear.
  (testing "graph"
    (testing "shows each starting entry without provenance"
      (doseq [id [:samples :domain :call-tree]]
        (testing id
          (let [graph (analysis-graph/graph {id {}})]
            (is (= [[:entry id]] (node-ids graph)))
            (is (str/includes? (label graph id) (pr-str id)))))))
    (testing "shows an analysis with its ID and operation"
      (let [graph (analysis-graph/graph
                   (analyse [[:quantiles {:id :q}]]
                            (metrics-samples observations 1)))]
        (is (= [[:entry :q] [:entry :samples]] (node-ids graph)))
        (is (str/includes? (label graph :q) ":q"))
        (is (str/includes? (label graph :q) ":quantiles"))))
    (testing "ignores other entries"
      (let [ignored {:viewer-output  [:table "text"]
                     :metric->values {[:elapsed-time] [1 2]}
                     :result         {:type :custom}
                     :note           nil}]
        (is (= {:nodes [] :edges []} (analysis-graph/graph ignored)))
        (is (= [[:entry :samples]]
               (node-ids (analysis-graph/graph
                          (assoc ignored :samples {})))))))
    (testing "has no nodes for an empty data map"
      (is (= {:nodes [] :edges []} (analysis-graph/graph {}))))
    (testing "has no node for a step that was skipped"
      ;; Density estimation does not support a digest.
      (is (= [[:entry :quantiles] [:entry :samples]]
             (node-ids (analysis-graph/graph
                        (analyse [:quantiles :kde-stats]
                                 (digest-samples observations 1)))))))))
