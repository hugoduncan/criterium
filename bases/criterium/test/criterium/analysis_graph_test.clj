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

(defn- input-edges
  "The source, reader and role of each edge."
  [graph]
  (mapv (juxt :from :to :role) (:edges graph)))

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
    (testing "shows no skipped step and no absent optional input"
      ;; Density estimation does not support a digest. Without outliers, stats
      ;; reads the samples only.
      (let [graph (analysis-graph/graph
                   (analyse [:kde-stats :stats]
                            (digest-samples observations 1)))]
        (is (= [[:entry :samples] [:entry :stats]] (node-ids graph)))
        (is (= [[[:entry :samples] [:entry :stats] :samples]]
               (input-edges graph)))))))

(deftest pipeline-test
  ;; A user traces both statistics to the samples and outliers that they read.
  ;; The edges must follow the records, not the order of the plan.
  (testing "graph"
    (let [data (analyse [[:quantiles {:id :q}]
                         [:outliers {:quantiles-id :q}]
                         :stats
                         [:bootstrap-stats {:seed 42 :n-bootstrap 50}]]
                        (metrics-samples observations 1))
          graph (analysis-graph/graph data)]
      (testing "shows each entry of a pipeline one time"
        (is (= [[:entry :bootstrap-stats]
                [:entry :outliers]
                [:entry :q]
                [:entry :samples]
                [:entry :stats]]
               (node-ids graph))))
      (testing "draws each recorded input to its reader, in a stable order"
        (is (= [[[:entry :outliers] [:entry :bootstrap-stats] :outliers]
                [[:entry :outliers] [:entry :stats] :outliers]
                [[:entry :q] [:entry :outliers] :quantiles]
                [[:entry :samples] [:entry :bootstrap-stats] :samples]
                [[:entry :samples] [:entry :outliers] :samples]
                [[:entry :samples] [:entry :q] :samples]
                [[:entry :samples] [:entry :stats] :samples]]
               (input-edges graph))))
      (testing "names the role on the edge"
        (is (= [[":outliers"] [":outliers"] [":quantiles"] [":samples"]
                [":samples"] [":samples"] [":samples"]]
               (mapv :lines (:edges graph)))))
      (testing "leaves the data map unchanged"
        (let [before (into {} data)]
          (analysis-graph/graph data)
          (is (= before data)))))))

(deftest identity-test
  ;; Sources with similar names must stay distinct, and a shared source must
  ;; stay one node.
  (testing "graph"
    (testing "keeps IDs that differ only by namespace apart"
      (let [graph (analysis-graph/graph
                   {:samples {}
                    :a/q     {:provenance {:inputs {:samples [:samples]}}}
                    :b/q     {:provenance {:inputs {:quantiles [:a/q]}}}})]
        (is (= [[:entry :a/q] [:entry :b/q] [:entry :samples]]
               (node-ids graph)))
        (is (= [[[:entry :a/q] [:entry :b/q] :quantiles]
                [[:entry :samples] [:entry :a/q] :samples]]
               (input-edges graph)))))
    (testing "shows a source outside the entries as its full path"
      (let [trace [:path-source [:capture :trace]]
            graph (analysis-graph/graph
                   {:capture {:trace {:records []}}
                    :flow    {:provenance
                              {:inputs {:trace [:capture :trace]}}}
                    :sites   {:provenance
                              {:inputs {:trace [:capture :trace]}}}})]
        (is (= [[:entry :flow] [:entry :sites] trace] (node-ids graph)))
        (is (str/includes? (label graph [:capture :trace])
                           "[:capture :trace]"))
        (is (= [[trace [:entry :flow] :trace] [trace [:entry :sites] :trace]]
               (input-edges graph)))))
    (testing "draws an edge for each role, with a path inside an entry"
      (let [graph (analysis-graph/graph
                   {:samples {:allocation-trace {:records []}}
                    :both    {:provenance
                              {:inputs {:samples  [:samples]
                                        :baseline [:samples]
                                        :trace    [:samples
                                                   :allocation-trace]}}}})]
        (is (= [[:entry :both] [:entry :samples]] (node-ids graph)))
        (is (= [[":baseline"]
                [":samples"]
                [":trace [:samples :allocation-trace]"]]
               (mapv :lines (:edges graph))))))))

(deftest missing-source-test
  ;; A removed value must not look like a present source.
  (testing "graph"
    (testing "marks a recorded input that is no longer present"
      (let [graph (analysis-graph/graph
                   (dissoc (analyse [:quantiles :outliers]
                                    (metrics-samples observations 1))
                           :quantiles))
            missing [:missing-source [:quantiles]]]
        (is (= [[:entry :outliers] [:entry :samples] missing]
               (node-ids graph)))
        (is (= [[[:entry :samples] [:entry :outliers] :samples]
                [missing [:entry :outliers] :quantiles]]
               (input-edges graph)))
        (is (str/includes? (label graph [:quantiles]) "[:quantiles]"))
        (is (str/includes? (label graph [:quantiles]) "missing source"))))
    (testing "keeps the full path of a value that is false or absent"
      (doseq [samples [{} {:allocation-trace false}]]
        (testing (pr-str samples)
          (is (= [[[:missing-source [:samples :allocation-trace]]
                   [:entry :flow]
                   :trace]]
                 (input-edges
                  (analysis-graph/graph
                   {:samples samples
                    :flow    {:provenance
                              {:inputs {:trace [:samples
                                                :allocation-trace]}}}})))))))))
