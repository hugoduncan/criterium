(ns criterium.analysis-graph.settings-test
  (:require
   [clojure.string :as str]
   [clojure.test :refer [deftest is testing]]
   [criterium.analyse-test :refer [metrics-samples]]
   [criterium.analyse.digest-samples-test :refer [digest-samples]]
   [criterium.analysis-graph :as analysis-graph]
   [criterium.benchmark :as benchmark]))

(def ^:private details [:detailed :differences])

(def ^:private observations
  "100 samples of two metrics. Only the elapsed time has an outlier."
  {[:elapsed-time]      (conj (vec (range 100 199)) 10000)
   [:thread-allocation] (vec (range 100 200))})

(defn- analyse
  "Run the real analyses of plan on samples."
  [plan samples]
  ((benchmark/->analyse plan) {:samples samples}))

(defn- lines
  "The label lines of the current entry with this ID, after the title."
  ([data id detail] (lines data id detail false))
  ([data id detail summaries?]
   (->> (analysis-graph/graph data {:detail detail :summaries? summaries?})
        :nodes
        (filter #(= [:entry id] [(:kind %) (:identity %)]))
        first
        :lines
        rest
        vec)))

(defn- record-lines
  "The label lines of an entry that a custom step wrote with this record."
  [record detail]
  (lines {:custom {:provenance record}} :custom detail))

(defn- line-of
  "The one line that starts with this text, or nil."
  [label-lines prefix]
  (let [found (filterv #(str/starts-with? % (str prefix " ")) label-lines)]
    (assert (<= (count found) 1))
    (first found)))

(deftest bootstrap-settings-test
  ;; A user sees how many resamples each metric used, and that this count is
  ;; not the count of the samples.
  (testing "graph"
    (let [samples      (metrics-samples observations 64)
          bootstrap    (fn [options]
                         (analyse [:quantiles
                                   :outliers
                                   [:bootstrap-stats options]]
                                  samples))
          default-data (bootstrap {:seed 42})
          request-data (bootstrap {:seed 42 :bootstrap-size 500})
          metric-lines (fn [data detail]
                         (filterv #(str/starts-with? % "metric ")
                                  (lines data :bootstrap-stats detail)))]
      (doseq [detail details]
        (testing detail
          (testing "shows the default resample count of each metric"
            (is (= ["metric [:elapsed-time]: :bootstrap-size 99"
                    "metric [:thread-allocation]: :bootstrap-size 100"]
                   (metric-lines default-data detail))))
          (testing "shows the requested resample count for each metric"
            (is (= ["metric [:elapsed-time]: :bootstrap-size 500"
                    "metric [:thread-allocation]: :bootstrap-size 500"]
                   (metric-lines request-data detail))))
          (testing "shows the same source for both requests"
            (is (= (lines default-data :samples detail)
                   (lines request-data :samples detail))))
          (testing "shows a supplied seed"
            (is (= ":seed 42"
                   (line-of (lines default-data :bootstrap-stats detail)
                            ":seed"))))
          (testing "shows a generated seed"
            (let [data (bootstrap {})
                  seed (get-in data [:bootstrap-stats :provenance
                                     :options :seed])]
              (is (int? seed))
              (is (= (str ":seed " seed)
                     (line-of (lines data :bootstrap-stats detail)
                              ":seed")))))))
      (testing "shows the other defaults in the detailed view only"
        (let [options (get-in default-data
                              [:bootstrap-stats :provenance :options])]
          (doseq [[k expected]
                  {:quantiles          (:quantiles options)
                   :estimate-quantiles (:estimate-quantiles options)
                   :min-samples        30}]
            (testing k
              (is (= (str k " " (pr-str expected))
                     (line-of (lines default-data :bootstrap-stats :detailed)
                              k)))
              (is (nil? (line-of
                         (lines default-data :bootstrap-stats :differences)
                         k))))))))))

(deftest settings-values-test
  ;; A user must see each quantile and the full metric path. Other values can
  ;; be large.
  (testing "graph"
    (let [many        (vec (range 100 200))
          metric-path (mapv #(keyword (str "k" %)) (range 20))
          record      {:requested {:x-quantiles many :limits many}
                       :options   {:x-quantiles many
                                   :limits      many
                                   :by-metric   {metric-path {:seed 1}}}}]
      (doseq [detail details]
        (testing detail
          (testing "shows all the effective quantiles"
            (let [data (analyse [[:quantiles
                                  {:quantiles [0.01 0.05 0.95 0.99]}]]
                                (metrics-samples observations 1))]
              (is (= (str ":quantiles requested [0.01 0.05 0.95 0.99],"
                          " used [0.01 0.05 0.1 0.25 0.5 0.75 0.9 0.95 0.99]")
                     (line-of (lines data :quantiles detail) ":quantiles")))))
          (testing "sorts the lines, and cuts neither quantiles nor a path"
            (is (= [":limits [100 101 102 103 104 105 106 107 ...]"
                    (str ":x-quantiles " (pr-str many))
                    (str "metric " (pr-str metric-path) ": :seed 1")]
                   (record-lines record detail)))))))
    (testing "shows the settings of one metric in a stable order"
      (is (= ["metric [:a]: \"x\" 3; :alpha 1; :seed 2"]
             (record-lines {:options {:by-metric {[:a] {:seed  2
                                                        "x"    3
                                                        :alpha 1}}}}
                           :detailed))))
    (testing "keeps the settings when a part has the wrong shape"
      (is (= [":by-metric not readable" ":seed 1"]
             (sort (record-lines {:options {:seed 1 :by-metric 5}}
                                 :detailed))))
      (is (= ["options not readable"
              ":seed requested 1, effective value not recorded"]
             (record-lines {:requested {:seed 1} :options 5} :detailed))))
    (testing "accepts a sorted map with other keys"
      (is (= ["\"x\" 1"]
             (record-lines {:options (sorted-map "x" 1)} :detailed))))
    (testing "does not change the settings when it adds summaries"
      (let [data (analyse [[:quantiles {:quantiles [0.99]}]]
                          (metrics-samples observations 1))]
        (doseq [detail details]
          (is (= (lines data :quantiles detail false)
                 (lines data :quantiles detail true))))))))

(deftest requested-effective-test
  ;; A request is not evidence of use. A user must see where they differ.
  (doseq [detail details]
    (testing (str "graph with detail " detail)
      (testing "shows a request with the full effective list"
        (is (= ":quantiles requested [0.99], used [0.1 0.25 0.5 0.75 0.9 0.99]"
               (line-of (lines (analyse [[:quantiles {:quantiles [0.99]}]]
                                        (metrics-samples observations 1))
                               :quantiles
                               detail)
                        ":quantiles"))))
      (testing "shows the method that a digest used in place of the request"
        (is (= ":outlier-method requested :medcouple, used :tukey"
               (line-of (lines (analyse [:quantiles
                                         [:outliers
                                          {:outlier-method :medcouple}]]
                                        (digest-samples observations 1))
                               :outliers
                               detail)
                        ":outlier-method"))))
      (testing "compares a request with the value of each metric"
        (is (= ["metric [:a]: :size requested 5, used 4"
                "metric [:b]: :size 5"]
               (record-lines {:requested {:size 5}
                              :options   {:by-metric {[:a] {:size 4}
                                                      [:b] {:size 5}}}}
                             detail))))
      (testing "says that a request has no recorded effective value"
        (is (= [":ess-id requested :ess, effective value not recorded"
                ":extra requested nil, effective value not recorded"]
               (record-lines {:requested {:ess-id :ess :extra nil}} detail))))
      (testing "omits a requested ID that the graph shows"
        (is (= []
               (record-lines {:inputs    {:samples [:logs]
                                          :trace   [:capture :trace]}
                              :requested {:id         :custom
                                          :samples-id :logs
                                          :trace-id   [:capture :trace]}}
                             detail))))
      (testing "keeps a request that is an ID only by its value or its key"
        (is (= [(str "\"samples-id\" requested :logs,"
                     " effective value not recorded")
                ":baseline :logs"
                ":other-id requested :capture, effective value not recorded"]
               (record-lines {:inputs    {:samples [:logs]
                                          :trace   [:capture :trace]}
                              :requested {:baseline    :logs
                                          :other-id    :capture
                                          "samples-id" :logs}
                              :options   {:baseline :logs}}
                             detail)))))))

(deftest equality-test
  ;; A record can hold the requested value in another form. That is not a
  ;; difference.
  (testing "graph"
    (testing "shows no request that equals the effective value"
      (doseq [[requested effective]
              [[50 50.0]
               [#{:a :b} [:b :a]]
               [[:b :a] (sorted-set :a :b)]
               [{:linear {:label "n"} :constant {:label "1"}}
                [:constant :linear]]]
              detail details]
        (testing (pr-str requested effective detail)
          (is (= [(str ":x " (pr-str effective))]
                 (record-lines {:requested {:x requested}
                                :options   {:x effective}}
                               detail))))))
    (testing "shows the metrics that an analysis selected from a set"
      (is (= [":metric-ids [:elapsed-time]"]
             (filterv #(str/includes? % "metric-ids")
                      (lines (analyse [[:quantiles
                                        {:metric-ids #{:elapsed-time}}]]
                                      (metrics-samples observations 1))
                             :quantiles
                             :differences)))))
    (testing "shows a request that differs"
      (doseq [[requested effective]
              [[50 51.0]
               [[:a :b] [:b :a]]
               [#{:a} [:a :b]]
               [{:linear {}} [:linear :constant]]
               [nil [:a]]
               ["50" 50]]]
        (testing (pr-str requested effective)
          (is (= [(str ":x requested " (pr-str requested)
                       ", used " (pr-str effective))]
                 (record-lines {:requested {:x requested}
                                :options   {:x effective}}
                               :differences))))))))

(deftest differences-key-test
  ;; The differences view keeps the settings that a user needs to repeat an
  ;; analysis, also those of a custom step.
  (testing "graph with detail :differences"
    (testing "keeps the methods, the seed and the resample count"
      (is (= [":method :a" ":n-bootstrap 10" ":seed 1" ":x-method :b"]
             (record-lines {:options {:method        :a
                                      :x-method      :b
                                      :seed          1
                                      :n-bootstrap   10
                                      :alpha         0.05
                                      :methods       [:c]
                                      "other-method" :d}}
                           :differences))))
    (testing "shows a default when it was requested"
      (is (= [":alpha 0.05"]
             (record-lines {:requested {:alpha 0.05}
                            :options   {:alpha 0.05 :max-modes 5}}
                           :differences))))
    (testing "omits a replicate size, which is not a resample count"
      (let [data (analyse [[:distribution-fit {:seed 1 :n-bootstrap 5}]]
                          (metrics-samples
                           {[:elapsed-time] (vec (range 100 200))}
                           1))
            size (get-in data [:distribution-fit :provenance :options
                               :by-metric [:elapsed-time] :bootstrap-size])
            line (str "metric [:elapsed-time]: :bootstrap-size " size)
            shows-size? (fn [detail]
                          (boolean (some #{line}
                                         (lines data
                                                :distribution-fit
                                                detail))))]
        (is (pos-int? size))
        (is (shows-size? :detailed))
        (is (not (shows-size? :differences)))
        (is (= ":n-bootstrap 5"
               (line-of (lines data :distribution-fit :differences)
                        ":n-bootstrap")))))))
