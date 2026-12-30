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

(defn- edges-of
  [graph kind]
  (filterv #(= kind (:kind %)) (:edges graph)))

(defn- input-edges
  "The source, reader and role of each input edge."
  [graph]
  (mapv (juxt :from :to :role) (edges-of graph :input)))

(defn- version-edges
  "The source and target of each version edge of this kind."
  [graph kind]
  (mapv (juxt :from :to) (edges-of graph kind)))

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

(deftest versions-test
  ;; Reuse of an ID must never show a value as the source of an analysis that
  ;; did not read it.
  (testing "graph"
    (testing "gives each recorded version its own node and inputs"
      (let [graph   (analysis-graph/graph
                     (analyse [:stats :quantiles :outliers :stats]
                              (metrics-samples observations 1)))
            earlier [:earlier-version [:stats 1]]]
        (is (= [earlier
                [:entry :outliers]
                [:entry :quantiles]
                [:entry :samples]
                [:entry :stats]]
               (node-ids graph)))
        (is (= [[[:entry :outliers] [:entry :stats] :outliers]
                [[:entry :quantiles] [:entry :outliers] :quantiles]
                [[:entry :samples] earlier :samples]
                [[:entry :samples] [:entry :outliers] :samples]
                [[:entry :samples] [:entry :quantiles] :samples]
                [[:entry :samples] [:entry :stats] :samples]]
               (input-edges graph)))
        (is (= [[earlier [:entry :stats]]]
               (version-edges graph :replaced-by)))
        (is (= [["replaced by"]]
               (mapv :lines (edges-of graph :replaced-by))))
        (is (str/includes? (label graph [:stats 1]) ":stats"))
        (is (str/includes? (label graph [:stats 1]) "earlier version"))))
    (testing "follows the versions of a step that reads its own ID"
      (let [own     {:inputs {:value [:x]}}
            graph   (analysis-graph/graph
                     {:x {:provenance (assoc own :previous own)}})
            earlier [:earlier-version [:x 1]]
            first-value [:unrecorded-value :x]]
        (is (= [earlier [:entry :x] first-value] (node-ids graph)))
        (is (= [[earlier [:entry :x] :value]
                [first-value earlier :value]]
               (input-edges graph)))
        (is (= [[earlier [:entry :x]]
                [first-value earlier]]
               (version-edges graph :replaced-by)))
        (is (str/includes? (label graph :x) ":x"))))
    (testing "shows the path that a step read inside its own ID"
      (is (= [[":value [:x :part]"]]
             (mapv :lines
                   (edges-of
                    (analysis-graph/graph
                     {:x {:provenance {:inputs {:value [:x :part]}}}})
                    :input)))))
    (testing "does not claim which version of a replaced ID was read"
      (let [graph   (analysis-graph/graph
                     (analyse [[:quantiles {:id :q}]
                               [:outliers {:quantiles-id :q}]
                               [:quantiles {:id :q}]]
                              (metrics-samples observations 1)))
            unknown [:version-not-recorded :q]]
        (is (= [[[:entry :samples] [:earlier-version [:q 1]] :samples]
                [[:entry :samples] [:entry :outliers] :samples]
                [[:entry :samples] [:entry :q] :samples]
                [unknown [:entry :outliers] :quantiles]]
               (input-edges graph)))
        (is (= [[[:earlier-version [:q 1]] unknown]
                [[:entry :q] unknown]]
               (version-edges graph :possible-version)))
        (is (= #{["possible version"]}
               (set (map :lines (edges-of graph :possible-version)))))
        (is (= 1 (count (filter #{unknown} (node-ids graph)))))))
    (testing "counts an earlier value without a record as a version"
      (let [graph   (analysis-graph/graph
                     {:x      {:provenance {:inputs {:value [:x]}}}
                      :reader {:provenance {:inputs {:value [:x :part]}}}
                      :other  {:provenance {:inputs {:value [:x]}}}})
            unknown [:version-not-recorded :x]]
        ;; :x has no :part, so that input is missing and not a version.
        (is (= [[[:missing-source [:x :part]] [:entry :reader] :value]
                [[:unrecorded-value :x] [:entry :x] :value]
                [unknown [:entry :other] :value]]
               (input-edges graph)))
        (is (= [[[:entry :x] unknown]
                [[:unrecorded-value :x] unknown]]
               (version-edges graph :possible-version)))))
    (testing "treats a starting entry with a record as replaced"
      (doseq [id [:samples :domain :call-tree]]
        (testing id
          (is (= [[[:version-not-recorded id] [:entry :reader] :value]]
                 (input-edges
                  (analysis-graph/graph
                   {id      {:provenance {:analysis :custom}}
                    :reader {:provenance {:inputs {:value [id]}}}})))))))
    (testing "follows a long chain of versions"
      (let [record (reduce (fn [previous _] {:previous previous})
                           {}
                           (range 10000))]
        (is (= 10001
               (count (:nodes (analysis-graph/graph
                               {:x {:provenance record}})))))))))

(deftest unreadable-record-test
  ;; A custom step can record any value. The graph must keep what it can read,
  ;; and say what it cannot.
  (testing "graph"
    (testing "keeps the node and names a part with the wrong shape"
      (doseq [[record expected]
              [[5 "provenance not readable"]
               [{:inputs [:samples]} "inputs not readable"]
               [{:inputs {:value :samples}} "input :value not readable"]
               [{:inputs {:value []}} "input :value not readable"]
               [{:previous :stats} "previous version not readable"]]]
        (testing (pr-str record)
          (let [graph (analysis-graph/graph {:samples {}
                                             :x       {:provenance record}})]
            (is (= [[:entry :samples] [:entry :x]] (node-ids graph)))
            (is (= [] (:edges graph)))
            (is (str/includes? (label graph :x) expected))))))
    (testing "keeps the readable inputs of the same record"
      (let [graph (analysis-graph/graph
                   {:samples {}
                    :x       {:provenance {:inputs {:bad     5
                                                    :samples [:samples]}}}})]
        (is (= [[[:entry :samples] [:entry :x] :samples]]
               (input-edges graph)))
        (is (str/includes? (label graph :x) "input :bad not readable"))))
    (testing "ends the chain at a previous version that is not readable"
      (let [graph   (analysis-graph/graph
                     {:x      {:provenance
                               {:previous {:inputs   {:value [:x]}
                                           :previous 5}}}
                      :reader {:provenance {:inputs {:value [:x]}}}})
            earlier [:earlier-version [:x 1]]]
        (is (= [[earlier [:entry :x]]
                [[:unrecorded-value :x] earlier]]
               (version-edges graph :replaced-by)))
        (is (= #{earlier [:entry :x] [:entry :reader] [:unrecorded-value :x]
                 [:version-not-recorded :x]}
               (set (node-ids graph))))
        (is (str/includes? (label graph [:x 1])
                           "previous version not readable"))))
    (testing "treats an ID with an unreadable previous version as replaced"
      (is (= [[[:version-not-recorded :x] [:entry :reader] :value]]
             (input-edges
              (analysis-graph/graph
               {:x      {:provenance {:previous 5}}
                :reader {:provenance {:inputs {:value [:x]}}}})))))
    (testing "treats a nil part as absent"
      (doseq [record [{:inputs nil :previous nil} {:inputs {:value nil}}]]
        (testing (pr-str record)
          (let [graph (analysis-graph/graph {:x {:provenance record}})]
            (is (= [] (:edges graph)))
            (is (not (str/includes? (label graph :x) "not readable")))))))))
