(ns criterium.analysis-graph-test
  (:require
   [clojure.string :as str]
   [clojure.test :refer [deftest is testing]]
   [criterium.analyse-test :refer [metrics-samples]]
   [criterium.analyse.digest-samples-test :refer [digest-samples]]
   [criterium.analysis-graph :as analysis-graph]
   [criterium.array :as arr]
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

(defn- all-lines
  "The label lines of the node with this kind and identity."
  [graph [kind identity]]
  (->> (:nodes graph)
       (filter #(= [kind identity] [(:kind %) (:identity %)]))
       first
       :lines))

(defn- title
  "The first label line of the node with this kind and identity."
  [graph node]
  (first (all-lines graph node)))

(defn- lines
  "The label lines of the node with this kind and identity, after the title."
  [graph node]
  (vec (rest (all-lines graph node))))

(defn- label
  "The label text of the node with this kind and identity."
  [graph node]
  (str/join "\n" (all-lines graph node)))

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
      (doseq [[case-name data]
              {"real analyses"
               (analyse [:transform-log
                         :quantiles
                         :outliers
                         :histogram
                         :stats
                         [:bootstrap-stats {:seed 42 :bootstrap-size 50}]]
                        (metrics-samples observations 64))
               "a replaced ID, a path source and a missing source"
               {:q       {:provenance {:previous {}}}
                :capture {:trace {:records []}}
                :reader  {:provenance {:inputs {:quantiles [:q]
                                                :trace     [:capture :trace]
                                                :removed   [:removed]}}}}}
              :let [expected (structure (analysis-graph/graph data))]]
        (testing case-name
          (is (seq (:nodes expected)))
          (doseq [detail [:detailed :differences]
                  summaries? [false true]
                  :let [options {:detail detail :summaries? summaries?}]]
            (testing (pr-str options)
              (is (= expected
                     (structure (analysis-graph/graph data options)))))))))))

(deftest shown-entry-test
  ;; Only the starting entries and the entries with provenance are analyses.
  ;; Other data, such as viewer output, must not appear.
  (testing "graph"
    (testing "shows each starting entry without provenance"
      (doseq [id [:samples :domain :call-tree]]
        (testing id
          (let [graph (analysis-graph/graph {id {}})]
            (is (= [[:entry id]] (node-ids graph)))
            (is (str/includes? (label graph [:entry id]) (pr-str id)))))))
    (testing "shows an analysis with its ID and operation"
      (let [graph (analysis-graph/graph
                   (analyse [[:quantiles {:id :q}]]
                            (metrics-samples observations 1)))]
        (is (= [[:entry :q] [:entry :samples]] (node-ids graph)))
        (is (= [":q (entry)" "operation :quantiles"]
               (take 2 (all-lines graph [:entry :q]))))))
    (testing "ignores other entries"
      (let [ignored {:viewer-output  [:table "text"]
                     :metric->values {[:elapsed-time] [1 2]}
                     :result         {:type :custom}
                     :note           nil
                     ;; A lookup in these can throw for a key of another type.
                     :by-name        (sorted-map "a" 1)
                     :by-path        (sorted-map [:elapsed-time] 1)
                     :names          (sorted-set "a")
                     :java-map       (java.util.TreeMap. {"a" 1})}]
        (is (= {:nodes [] :edges []} (analysis-graph/graph ignored)))
        (is (= [[:entry :samples]]
               (node-ids (analysis-graph/graph
                          (assoc ignored :samples {})))))))
    (testing "has no nodes for an empty data map"
      (is (= {:nodes [] :edges []} (analysis-graph/graph {}))))
    (testing "shows no skipped step and no absent optional input"
      ;; Without a :kde step in the plan, kde-stats returns the data
      ;; unchanged. Without outliers, stats reads the samples only.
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
                         [:bootstrap-stats {:seed 42 :bootstrap-size 50}]]
                        (metrics-samples observations 1))
          values-of (fn [result]
                      (update-vals (get-in result [:samples :metric->values])
                                   #(arr/fold % conj [])))
          before (into {} data)
          ;; The two data maps share the arrays that hold the observations.
          values (values-of data)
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
        (is (= before data))
        (is (= values (values-of data)))))))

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
        (is (= "[:capture :trace] (path)" (title graph trace)))
        (is (= [[trace [:entry :flow] :trace] [trace [:entry :sites] :trace]]
               (input-edges graph)))))
    (testing "keeps a path source that is a sorted map"
      (let [trace [:path-source [:capture :trace]]
            graph (analysis-graph/graph
                   {:capture {:trace (sorted-map "a" 1)}
                    :flow    {:provenance
                              {:inputs {:trace [:capture :trace]}}}})]
        (is (= [[:entry :flow] trace] (node-ids graph)))
        (is (= [[trace [:entry :flow] :trace]] (input-edges graph)))))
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
        (is (str/includes? (label graph missing) "[:quantiles]"))
        (is (str/includes? (label graph missing) "missing source"))))
    (testing "keeps the full path of a value that is false or absent"
      (doseq [samples [{} {:allocation-trace false} (sorted-map "a" 1)]]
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
        (is (str/starts-with? (title graph earlier)
                              ":stats (earlier version"))))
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
        (is (= ":x (earlier value, not recorded)"
               (title graph first-value)))))
    (testing "links each earlier version to the next one"
      (let [own         {:inputs {:value [:x]}}
            graph       (analysis-graph/graph
                         {:x {:provenance
                              (assoc own :previous (assoc own :previous own))}})
            second-last [:earlier-version [:x 1]]
            third-last  [:earlier-version [:x 2]]
            first-value [:unrecorded-value :x]]
        (is (= [second-last third-last [:entry :x] first-value]
               (node-ids graph)))
        (is (= [[second-last [:entry :x] :value]
                [third-last second-last :value]
                [first-value third-last :value]]
               (input-edges graph)))
        (is (= [[second-last [:entry :x]]
                [third-last second-last]
                [first-value third-last]]
               (version-edges graph :replaced-by)))
        (is (= ["1" "2"]
               (map #(re-find #"\d+" (title graph %))
                    [second-last third-last])))))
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
        (is (= 1 (count (filter #{unknown} (node-ids graph)))))
        (is (= ":q (version not recorded)" (title graph unknown)))))
    (testing "counts an earlier value without a record as a version"
      (let [graph   (analysis-graph/graph
                     {:x      {:provenance {:inputs {:value [:x]}}}
                      :reader {:provenance {:inputs {:value [:x]}}}})
            unknown [:version-not-recorded :x]]
        (is (= [[[:unrecorded-value :x] [:entry :x] :value]
                [unknown [:entry :reader] :value]]
               (input-edges graph)))
        (is (= [[[:entry :x] unknown]
                [[:unrecorded-value :x] unknown]]
               (version-edges graph :possible-version)))))
    (testing "applies the missing source rule before the replaced ID rule"
      (is (= [[[:missing-source [:x :part]] [:entry :reader] :value]
              [[:unrecorded-value :x] [:entry :x] :value]]
             (input-edges
              (analysis-graph/graph
               {:x      {:provenance {:inputs {:value [:x]}}}
                :reader {:provenance {:inputs {:value [:x :part]}}}})))))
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
               [{:previous :stats} "previous version not readable"]
               [{:requested [:seed]} "requested options not readable"]
               [{:options [:seed]} "options not readable"]
               [{:options {:by-metric 5}} ":by-metric not readable"]
               [{:options {:by-metric {[:a] 5}}}
                "metric [:a] not readable"]]]
        (testing (pr-str record)
          (let [graph (analysis-graph/graph {:samples {}
                                             :x       {:provenance record}})]
            (is (= [[:entry :samples] [:entry :x]] (node-ids graph)))
            (is (= [] (:edges graph)))
            (is (str/includes? (label graph [:entry :x]) expected))))))
    (testing "keeps the node of a record that is a sorted map"
      (doseq [record [(sorted-map "a" 1)
                      {:previous (sorted-map "a" 1)}]]
        (testing (pr-str record)
          (is (some #{[:entry :x]}
                    (node-ids (analysis-graph/graph
                               {:x {:provenance record}})))))))
    (testing "keeps the readable inputs of the same record"
      (let [graph (analysis-graph/graph
                   {:samples {}
                    :x       {:provenance {:options 5
                                           :inputs  {:bad     5
                                                     :samples [:samples]}}}})]
        (is (= [[[:entry :samples] [:entry :x] :samples]]
               (input-edges graph)))
        (is (= ["input :bad not readable" "options not readable"]
               (lines graph [:entry :x])))))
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
        (is (= [earlier
                [:entry :reader]
                [:entry :x]
                [:unrecorded-value :x]
                [:version-not-recorded :x]]
               (node-ids graph)))
        (is (str/includes? (label graph earlier)
                           "previous version not readable"))))
    (testing "treats an ID with an unreadable previous version as replaced"
      (is (= [[[:version-not-recorded :x] [:entry :reader] :value]]
             (input-edges
              (analysis-graph/graph
               {:x      {:provenance {:previous 5}}
                :reader {:provenance {:inputs {:value [:x]}}}})))))
    (testing "treats a nil part as absent"
      (doseq [record [{:inputs nil :previous nil :options nil :requested nil}
                      {:inputs {:value nil}}
                      {:options {:by-metric nil}}
                      {:options {:by-metric {[:a] nil}}}]]
        (testing (pr-str record)
          (let [graph (analysis-graph/graph {:x {:provenance record}})]
            (is (= [] (:edges graph)))
            (is (not (str/includes? (label graph [:entry :x])
                                    "not readable")))))))))

(deftest values-test
  ;; An ID or a path must be complete to identify a value, and no label can
  ;; depend on the caller.
  (testing "graph"
    (let [long-id (keyword (apply str (repeat 200 "i")))
          path    (into [:samples] (map #(keyword (str "k" %))) (range 20))
          data    {:samples (assoc-in {} (rest path) 1)
                   long-id  {:provenance {:inputs {:value path}}}
                   :a/b     {:provenance
                             {:analysis {:x/y 1
                                         :x/z ["s" (with-meta 'sym {:m 1})]}
                              :inputs   {:own [long-id]}}}}
          graph   (binding [*print-namespace-maps* false]
                    (analysis-graph/graph data))]
      (testing "shows a complete ID and a complete edge path"
        (is (str/includes? (label graph [:entry long-id]) (pr-str long-id)))
        (is (= #{[":own"] [(str ":value " (pr-str path))]}
               (set (map :lines (:edges graph))))))
      (testing "does not depend on the print settings of the caller"
        (is (= graph
               (binding [*print-length*         1
                         *print-level*          1
                         *print-readably*       false
                         *print-dup*            true
                         *print-meta*           true
                         *print-namespace-maps* true]
                 (analysis-graph/graph data))))))))

(deftest sample-metadata-test
  ;; Statistics come from samples, and each sample is a batch of evaluations.
  ;; The source must show both, and must not invent a field.
  (testing "graph"
    (let [product "100 samples × 64 evaluations per sample = 6,400 evaluations"
          samples (metrics-samples observations 64)]
      (testing "shows the counts on the source and not on its consumers"
        (let [graph (analysis-graph/graph
                     (analyse [:stats] (dissoc samples :eval-count)))]
          (is (= ["type :criterium/metrics-samples" product]
                 (lines graph [:entry :samples])))
          (is (not (str/includes? (label graph [:entry :stats]) "100")))
          (is (not (str/includes? (label graph [:entry :stats])
                                  "evaluation")))))
      (testing "shows a recorded evaluation count without a calculation"
        (is (= ["type :criterium/metrics-samples"
                "100 samples"
                "64 evaluations per sample"
                "6,401 evaluations"]
               (lines (analysis-graph/graph
                       {:samples (assoc samples :eval-count 6401)})
                      [:entry :samples]))))
      (testing "names a digest, and omits the fields that it does not have"
        (is (= ["type :criterium/digest" "100 samples"]
               (lines (analysis-graph/graph
                       {:samples (dissoc (digest-samples observations 64)
                                         :batch-size
                                         :eval-count)})
                      [:entry :samples]))))
      (testing "recognises a type that derives from metric samples"
        (is (= ["type :criterium/collected-metrics-samples" "1 sample"]
               (lines (analysis-graph/graph
                       {:samples {:type :criterium/collected-metrics-samples
                                  :num-samples 1}})
                      [:entry :samples]))))
      (testing "names a count that is not a number"
        (is (= ["type :criterium/metrics-samples"
                ":num-samples not readable"
                "64 evaluations per sample"]
               (lines (analysis-graph/graph
                       {:samples {:type        :criterium/metrics-samples
                                  :num-samples "100"
                                  :batch-size  64}})
                      [:entry :samples]))))
      (testing "keeps the node of samples in a sorted map"
        (is (= [[:entry :samples]]
               (node-ids (analysis-graph/graph
                          {:samples (sorted-map "a" 1)})))))
      (testing "shows a large count in full, in all locales"
        (let [locale (java.util.Locale/getDefault)]
          (try
            (java.util.Locale/setDefault java.util.Locale/GERMANY)
            (is (str/ends-with?
                 (label (analysis-graph/graph
                         {:samples {:type        :criterium/metrics-samples
                                    :num-samples Long/MAX_VALUE
                                    :batch-size  10}})
                        [:entry :samples])
                 " = 92,233,720,368,547,758,070 evaluations"))
            (finally
              (java.util.Locale/setDefault locale)))))
      (testing "shows no counts of an entry that holds no measurements"
        (doseq [value [{:type :custom :num-samples 100} '(1) 5]]
          (testing (pr-str value)
            (is (not (str/includes?
                      (label (analysis-graph/graph {:domain value})
                             [:entry :domain])
                      "sample")))))))))

(deftest no-observations-test
  ;; Observations and viewer output can be large or private.
  (testing "graph"
    (testing "shows no observation and no viewer output"
      (let [observation 987654321
            values      {[:elapsed-time] (vec (repeat 100 observation))}]
        (doseq [[field samples]
                {:metric->values (metrics-samples values 1)
                 :metric->digest (digest-samples values 1)}
                summaries? [false true]]
          (testing (pr-str field {:summaries? summaries?})
            (let [;; The real values do not print this number: an array prints
                  ;; no elements, and a derived value is a logarithm.
                  retain (fn [data id]
                           (assert (get-in data [id field]))
                           (assoc-in data [id field] {[:a] observation}))
                  graph  (-> (analyse [:quantiles :transform-log] samples)
                             (retain :samples)
                             (retain :log-samples)
                             (assoc :viewer-output [observation])
                             (analysis-graph/graph
                              {:summaries? summaries?}))]
              (is (= [[:entry :log-samples] [:entry :quantiles]
                      [:entry :samples]]
                     (node-ids graph)))
              (is (not (str/includes?
                        (str/replace (pr-str graph) "," "")
                        (str observation)))))))))))

(deftest derived-samples-test
  ;; Samples that an analysis derives have the counts of their source. The
  ;; graph shows the counts one time, on the source where possible.
  (let [samples   (metrics-samples observations 64)
        type-line "type :criterium/metrics-samples"
        retained  (str "100 samples × 64 evaluations per sample"
                       " = 6,400 evaluations")
        ;; The options of these analyses give no lines in this view.
        log-lines (fn [data id]
                    (rest (lines (analysis-graph/graph data
                                                       {:detail :differences})
                                 [:entry id])))]
    (testing "graph"
      (testing "shows only the type of samples whose source shows the counts"
        (is (= [type-line]
               (log-lines (analyse [:transform-log] samples) :log-samples))))
      (testing "follows an earlier version to its own source"
        (is (= [type-line]
               (log-lines (analyse [[:transform-log {:id :logs}]
                                    [:transform-log {:id         :logs
                                                     :samples-id :logs}]]
                                   samples)
                          :logs))))
      (testing "shows the retained counts when no source shows them"
        (doseq [[case-name plan]
                {"samples replaced in place"
                 [[:transform-log {:id :samples}]]
                 "samples replaced in place two times"
                 [[:transform-log {:id :samples}]
                  [:transform-log {:id :samples}]]}]
          (testing case-name
            (is (= [type-line retained]
                   (log-lines (analyse plan samples) :samples))))))
      (testing "shows the retained counts when the source was removed"
        (is (= [type-line retained]
               (log-lines (dissoc (analyse [:transform-log] samples) :samples)
                          :log-samples)))))))

(deftest allocation-trace-test
  ;; A trace has its own evaluations. They are not those of the samples that
  ;; can contain it.
  (testing "graph"
    (let [trace   {:type         :criterium/allocation-trace
                   :records      []
                   :thread-id    1
                   :eval-count   1500
                   :elapsed-time 10}
          reading (fn [path] {:provenance {:inputs {:trace path}}})
          prefix  "allocation trace at [:samples :allocation-trace]"]
      (testing "shows a trace that an analysis read inside the samples"
        (let [samples (assoc (metrics-samples observations 1)
                             :allocation-trace trace)
              path    [:samples :allocation-trace]]
          (is (= ["type :criterium/metrics-samples"
                  "100 samples"
                  "1 evaluation per sample"
                  "100 evaluations"
                  (str prefix ": 1,500 evaluations")]
                 (lines (analysis-graph/graph {:samples samples
                                               :flow    (reading path)
                                               :sites   (reading path)})
                        [:entry :samples])))
          (testing "and not a trace that no analysis read"
            (is (not (str/includes?
                      (label (analysis-graph/graph {:samples samples})
                             [:entry :samples])
                      "allocation trace"))))))
      (testing "states what it can read of the evaluation count"
        (doseq [[eval-count expected]
                {nil prefix
                 "1" (str prefix ": :eval-count not readable")}]
          (is (= [expected]
                 (lines (analysis-graph/graph
                         {:samples {:allocation-trace
                                    (assoc trace :eval-count eval-count)}
                          :flow    (reading [:samples :allocation-trace])})
                        [:entry :samples])))))
      (testing "shows the counts of a trace outside the entries"
        (is (= ["type :criterium/allocation-trace" "1,500 evaluations"]
               (lines (analysis-graph/graph
                       {:capture {:trace trace}
                        :flow    (reading [:capture :trace])})
                      [:path-source [:capture :trace]])))))))

(deftest dot-text-test
  ;; Graphviz gives a meaning to some characters. A name in the data must not
  ;; change the graph or its labels.
  (testing "dot"
    (testing "writes the nodes and edges with generated names"
      (is (= (str "digraph {\n"
                  "  node [shape=box];\n"
                  "  n0 [label=\":q (entry)\\loperation :quantiles\\l\","
                  " style=solid];\n"
                  "  n1 [label=\":samples (entry)\\l\", style=solid];\n"
                  "  n1 -> n0 [label=\":samples\\l\", style=solid];\n"
                  "}\n")
             (analysis-graph/dot
              {:samples {}
               :q       {:provenance {:analysis :quantiles
                                      :inputs   {:samples [:samples]}}}}))))
    (testing "writes a valid graph for an empty data map"
      (is (= "digraph {\n  node [shape=box];\n}\n" (analysis-graph/dot {}))))
    (testing "keeps special characters as text in each label"
      (doseq [[character value escaped]
              [["quote" "\"" "\\\"\\\\\\\"\\\""]
               ["backslash" "\\" "\\\"\\\\\\\\\\\""]
               ["label escape" (keyword "\\N") ":\\\\N"]
               ["line feed" (keyword "a\nb") ":a\\\\nb"]
               ["carriage return" (keyword "a\rb") ":a\\\\rb"]
               ["angle brackets" (keyword "<b>") ":<b>"]
               ["record shape" (keyword "{a|b}") ":{a|b}"]
               ["entity" (keyword "&lt;") ":&amp;lt;"]
               ["ampersand" (keyword "a&b") ":a&amp;b"]]]
        (testing character
          (let [text (analysis-graph/dot
                      {value   {:provenance {:options {:x value}}}
                       :reader {:provenance
                                {:inputs {value [value :part]}}}})]
            (doseq [[place expected]
                    {"ID"     (str "\"" escaped " (entry)\\l")
                     "option" (str "\\l:x " escaped "\\l\"")
                     "path"   (str "\"[" escaped " :part] (missing source)")
                     "role"   (str "[label=\"" escaped "\\l\"")}]
              (testing place
                (is (str/includes? text expected))))))))
    (testing "does not depend on the order of maps"
      ;; A map with more than 8 keys has the same order for each insertion
      ;; order of these keys.
      (let [ids     (map #(keyword (str "k" %)) (range 5))
            data-of (fn [ordered-ids]
                      (into {}
                            (map (fn [id]
                                   [id {:provenance
                                        {:options (zipmap ordered-ids
                                                          (repeat 1))
                                         :inputs  (into {}
                                                        (map #(vector % [%]))
                                                        ordered-ids)}}]))
                            ordered-ids))]
        (is (= (analysis-graph/dot (data-of ids))
               (analysis-graph/dot (data-of (reverse ids)))))))
    (testing "passes the options to the labels"
      (let [data {:x {:provenance {:options {:alpha 0.05}}}}]
        (is (str/includes? (analysis-graph/dot data) ":alpha"))
        (is (not (str/includes? (analysis-graph/dot
                                 data
                                 {:detail :differences})
                                ":alpha")))))
    (testing "has no empty label line"
      ;; Graphviz omits an empty line from its output.
      (let [data  (analyse [:quantiles :outliers :stats :stats :histogram]
                           (metrics-samples observations 64))
            graph (analysis-graph/graph data {:summaries? true})]
        (doseq [{:keys [lines]} (concat (:nodes graph) (:edges graph))]
          (is (seq lines))
          (is (not-any? str/blank? lines)))))))
