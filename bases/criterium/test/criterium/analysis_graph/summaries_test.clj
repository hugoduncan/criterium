(ns criterium.analysis-graph.summaries-test
  (:require
   [clojure.string :as str]
   [clojure.test :refer [deftest is testing]]
   [criterium.analyse-test :refer [metrics-samples]]
   [criterium.analyse.digest-samples-test :refer [digest-samples]]
   [criterium.analysis-graph :as analysis-graph]
   [criterium.benchmark :as benchmark]))

(def ^:private details [:detailed :differences])

(def ^:private one-outlier
  "100 samples of two metrics. Only the elapsed time has an outlier."
  {[:elapsed-time]      (conj (vec (range 100 199)) 10000)
   [:thread-allocation] (vec (range 100 200))})

(def ^:private elapsed-times
  "100 samples with two modes. Each half is near one of them."
  {[:elapsed-time] (mapv (fn [i]
                           (let [p (/ (+ (double i) 0.5) 100.0)]
                             (+ (if (< p 0.5) 1000.0 1500.0)
                                (* 10.0 (Math/log (/ p (- 1.0 p)))))))
                         (range 100))})

(defn- analyse
  "Run the real analyses of plan on samples."
  [plan samples]
  ((benchmark/->analyse plan) {:samples samples}))

(defn- lines
  "The label lines of the current entry with this ID."
  [graph id]
  (->> (:nodes graph)
       (filter #(= [:entry id] [(:kind %) (:identity %)]))
       first
       :lines))

(defn- results
  "The summary lines of the current entry with this ID."
  ([data id] (results data id :detailed))
  ([data id detail]
   (filterv #(str/starts-with? % "result ")
            (lines (analysis-graph/graph data
                                         {:detail detail :summaries? true})
                   id))))

(defn- custom
  "Data in which a custom step wrote value and read the samples at :samples."
  [value samples]
  {:samples samples
   :custom  (assoc value :provenance {:inputs {:samples [:samples]}})})

(defn- histogram-of
  "A retained histogram of one metric."
  [result]
  {:type :criterium/histogram :histograms {[:a] result}})

(deftest outlier-summary-test
  ;; The outliers explain the default resample counts. A user must see the
  ;; unit, because a digest does not hold the observations.
  (testing "graph with summaries"
    (doseq [detail details
            options [{:seed 42} {:seed 42 :bootstrap-size 500}]]
      (testing (str "shows the outliers of each metric for " detail options)
        (is (= [(str "result for metric [:elapsed-time]: outliers: 1 sample"
                     " {:high-severe 1}")
                "result for metric [:thread-allocation]: outliers: 0 samples"]
               (results (analyse [:quantiles
                                  :outliers
                                  [:bootstrap-stats options]]
                                 (metrics-samples one-outlier 64))
                        :outliers
                        detail)))))
    (testing "shows the observations of a digest and not its centroids"
      (let [values   (into (vec (take 9900 (cycle (range 100 110))))
                           (repeat 100 10000))
            data     (analyse [:quantiles :outliers]
                              (digest-samples {[:elapsed-time] values} 1))
            retained (get-in data [:outliers :outliers :elapsed-time])
            total    (reduce + (vals (:outlier-counts retained)))]
        (is (not= total (count (:outliers retained))))
        (is (= [(str "result for metric [:elapsed-time]: outliers: " total
                     " estimated observations {:high-severe " total "}")]
               (results data :outliers)))))
    (let [outliers (fn [result]
                     {:type     :criterium/outliers
                      :outliers {:a {:b result}}})
          counted  (outliers {:outlier-counts {:low-mild 1 :high-mild 2}})
          prefix   "result for metric [:a :b]: "]
      (testing "takes the unit through a log transform of the same ID"
        (is (= [(str "result for metric [:elapsed-time]: outliers: 1 sample"
                     " {:high-severe 1}")]
               (results
                (analyse [[:transform-log {:id :x}]
                          [:quantiles {:samples-id :x}]
                          [:outliers {:id           :x
                                      :samples-id   :x
                                      :quantiles-id :quantiles}]]
                         (metrics-samples
                          {[:elapsed-time] (one-outlier [:elapsed-time])}
                          1))
                :x))))
      (testing "says that the unit of a custom source is not determined"
        (is (= [(str prefix "outliers: 3, unit not determined"
                     " {:high-mild 2, :low-mild 1}")]
               (results (custom counted {:type :custom}) :custom)
               (results (dissoc (custom counted {}) :samples) :custom))))
      (testing "does not show an absent count as zero"
        (doseq [result [{:outliers {0 :high-mild}}
                        {:outlier-counts nil}
                        {:outlier-counts {}}
                        {:outlier-counts {:high-mild nil}}]]
          (testing (pr-str result)
            (is (= [] (results (custom (outliers result) {}) :custom))))))
      (testing "names counts that are not readable"
        (doseq [counts [5 {:high-mild "1"}]]
          (is (= [(str prefix ":outlier-counts not readable")]
                 (results (custom (outliers {:outlier-counts counts}) {})
                          :custom))))))))

(deftest result-summary-test
  ;; Each line shows a recorded result, so that a user does not have to open
  ;; the data map.
  (testing "graph with summaries"
    (let [samples (metrics-samples elapsed-times 64)
          line    #(str "result for metric [:elapsed-time]: " %)
          scale   " (per batch of 64 evaluations)"]
      (testing "shows the bins of a histogram"
        (let [data   (analyse [:quantiles :outliers :histogram] samples)
              result (get-in data [:histograms :histograms [:elapsed-time]])]
          (is (pos? (:num-bins result)))
          (is (= [(line (str (:num-bins result) " bins, bin width "
                             (:width result) scale))]
                 (results data :histograms)))))
      (testing "shows no bin width of a digest histogram with unequal bins"
        (let [data   (analyse [:quantiles :outliers :histogram]
                              (digest-samples one-outlier 64))
              result (get-in data [:histograms :histograms [:elapsed-time]])]
          (is (apply not= (:widths result)))
          (is (= (line (str (:num-bins result) " bins"))
                 (first (results data :histograms))))))
      (testing "shows the bandwidth, grid size and modes of a density"
        (let [data   (analyse [[:kde {:samples-id  :samples
                                      :seed        1
                                      :n-bootstrap 5
                                      :n-points    64}]
                               [:modes {:samples-id  :samples
                                        :seed        1
                                        :n-bootstrap 5}]]
                              samples)
              result (get-in data [:kde :kdes [:elapsed-time]])
              n      (get-in data [:modes :modes [:elapsed-time] :n-modes])]
          (is (= [(line (str "bandwidth " (:bandwidth result) scale
                             ", grid size 64 points"))]
                 (results data :kde)))
          (is (= 2 n))
          (is (= [(line "2 modes")]
                 (results data :modes)))))
      (testing "shows the results of an autocorrelation"
        (let [data  (analyse [:autocorrelation
                              :autocorrelation-classification
                              :effective-sample-size-analysis]
                             samples)
              class (get-in data [:autocorrelation-classification
                                  :classification-data
                                  [:elapsed-time]
                                  :classification])
              sizes (get-in data [:effective-sample-size
                                  :effective-sample-size-data
                                  [:elapsed-time]
                                  :effective-sample-size])]
          (is (keyword? class))
          (is (= [(line (str "classification " class))]
                 (results data :autocorrelation-classification)))
          (is (= 100 (:n-original sizes)))
          (is (= [(line (str "effective sample size " (:n-effective sizes)
                             ", calculated from 100 samples"))]
                 (results data :effective-sample-size)))))
      (testing "shows the selected distribution"
        (let [data (analyse [[:distribution-fit {:seed 1 :n-bootstrap 5}]]
                            samples)
              best (get-in data
                           [:distribution-fit :fits [:elapsed-time]
                            :best-model])]
          (is (keyword? best))
          (is (= [(line (str "selected distribution " best))]
                 (results data :distribution-fit))))))
    (testing "shows a bin width only when all bins share it"
      (doseq [[widths expected]
              [[[2 2.0]
                [(str "result for metric [:a]: bin width 2"
                      " (per evaluation)")]]
               [[2 3] []]
               [[] []]]]
        (testing (pr-str widths)
          (is (= expected
                 (results (custom (histogram-of {:widths widths})
                                  {:batch-size 1})
                          :custom))))))
    (testing "names a field with the wrong shape and keeps the others"
      (let [data (custom (histogram-of {:num-bins "3" :width 2})
                         {:batch-size 1})]
        (is (= [(str "result for metric [:a]: :num-bins not readable,"
                     " bin width 2 (per evaluation)")]
               (results data :custom)))
        (is (= 1 (count (:edges (analysis-graph/graph
                                 data
                                 {:summaries? true}))))))
      (doseq [[value-type field result expected]
              [[:histogram :histograms {:width "2"} ":width"]
               [:histogram :histograms {:widths [2 nil]} ":widths"]
               [:kde :kdes {:bandwidth :wide} ":bandwidth"]
               [:kde :kdes {:grid 512} ":grid"]
               [:modes :modes {:n-modes [1]} ":n-modes"]
               [:autocorrelation-classification :classification-data
                {:classification {}} ":classification"]
               [:effective-sample-size :effective-sample-size-data
                {:effective-sample-size 5} ":effective-sample-size"]
               [:distribution-fit :fits {:best-model 1} ":best-model"]]]
        (testing expected
          (is (= [(str "result for metric [:a]: " expected " not readable")]
                 (results (custom {:type (keyword "criterium"
                                                  (name value-type))
                                   field {[:a] result}}
                                  {})
                          :custom))))))
    (testing "names results that are not maps"
      (is (= ["result for metric [:a] not readable"]
             (results (custom (histogram-of 5) {}) :custom)))
      (is (some #{":histograms not readable"}
                (lines (analysis-graph/graph
                        (custom {:type :criterium/histogram :histograms 5} {})
                        {:summaries? true})
                       :custom))))
    (testing "shows no line for an absent result"
      (doseq [value [{:type :criterium/histogram}
                     (histogram-of nil)
                     (histogram-of {})
                     (histogram-of {:num-bins nil :width nil :widths nil})
                     {:type :criterium/effective-sample-size
                      :effective-sample-size-data
                      {[:a] {:effective-sample-size (sorted-map "a" 1)}}}]]
        (testing (pr-str value)
          (is (= [] (results (custom value {}) :custom))))))))

(deftest scale-test
  ;; A width has no meaning without its scale. The graph must not claim a scale
  ;; that the records do not show.
  (testing "graph with summaries"
    (let [scale-of (fn [data id]
                     (second (re-find #"bin width [^ ]+ \((.*)\)$"
                                      (first (results data id)))))
          width    (histogram-of {:width 2})
          reading  (fn [id analysis]
                     {:provenance {:analysis analysis
                                   :inputs   {:samples [id]}}})]
      (testing "shows the scale of the samples"
        (doseq [[samples expected]
                [[{:batch-size 64} "per batch of 64 evaluations"]
                 [{:batch-size 1} "per evaluation"]
                 [{} "sample scale, batch size not recorded"]
                 [{:batch-size "64"} "scale not determined"]]]
          (testing (pr-str samples)
            (is (= expected (scale-of (custom width samples) :custom))))))
      (testing "shows the scale of samples outside the entries"
        (is (= "per batch of 64 evaluations"
               (scale-of {:capture {:run {:batch-size 64}}
                          :custom  (assoc width :provenance
                                          {:inputs
                                           {:samples [:capture :run]}})}
                         :custom))))
      (testing "follows each log transform"
        (let [data (analyse [:transform-log
                             :quantiles
                             :outliers
                             [:histogram {:samples-id :log-samples}]]
                            (metrics-samples elapsed-times 64))]
          (is (= "logarithm of per batch of 64 evaluations"
                 (scale-of data :histograms))))
        (is (= "logarithm of logarithm of per evaluation"
               (scale-of {:samples {:batch-size 1}
                          :x       (reading :samples :transform-log)
                          :y       (reading :x :transform-log)
                          :custom  (merge width (reading :y :custom))}
                         :custom))))
      (testing "does not claim a scale that the records do not show"
        (doseq [[case-name data]
                {"a source that was replaced"
                 {:samples (merge {:batch-size 1} (reading :raw :custom))
                  :custom  (merge width (reading :samples :custom))}
                 "a custom transform"
                 {:samples {:batch-size 1}
                  :x       (merge {:batch-size 1} (reading :samples :custom))
                  :custom  (merge width (reading :x :custom))}
                 "a source whose record has none of the fields"
                 {:x      {:provenance (sorted-map "a" 1)}
                  :custom (merge width (reading :x :custom))}
                 "a source that was removed"
                 {:custom (merge width (reading :samples :custom))}
                 "no source"
                 {:custom (assoc width :provenance {})}
                 "log transforms that name each other"
                 {:x      (reading :y :transform-log)
                  :y      (reading :x :transform-log)
                  :custom (merge width (reading :x :custom))}
                 "custom records that name each other"
                 {:x      (merge width (reading :custom :custom))
                  :custom (merge width (reading :x :custom))}}]
          (testing case-name
            (is (= "scale not determined" (scale-of data :custom)))))))))

(deftest independence-test
  ;; Summaries are an addition. They must not change what a user reads about
  ;; the flow and settings, or repeat the estimates of the reports.
  (testing "graph"
    (let [data (analyse [:quantiles
                         :outliers
                         :transform-log
                         :histogram
                         [:kde {:seed 1 :n-bootstrap 5 :n-points 64}]
                         :stats
                         [:bootstrap-stats {:seed 1 :bootstrap-size 50}]]
                        (metrics-samples elapsed-times 64))
          without-results
          (fn [graph]
            (update graph :nodes
                    (partial mapv
                             (fn [node]
                               (update node :lines
                                       (partial filterv
                                                #(not (str/starts-with?
                                                       %
                                                       "result "))))))))]
      (doseq [detail details]
        (testing detail
          (let [off (analysis-graph/graph data {:detail detail})
                on  (analysis-graph/graph data {:detail     detail
                                                :summaries? true})]
            (testing "changes only the summary lines"
              (is (not= off on))
              (is (= off (without-results off) (without-results on))))
            (testing "puts the summary lines after all other lines"
              (is (= (map :lines (:nodes off))
                     (map #(take (count (:lines %1)) (:lines %2))
                          (:nodes off)
                          (:nodes on)))))
            (testing "shows no estimate or confidence interval"
              (let [bootstrap (get-in data [:bootstrap-stats :bootstrap
                                            :elapsed-time])
                    estimates (into
                               (vals (select-keys
                                      (get-in data
                                              [:stats :stats :elapsed-time])
                                      [:mean :variance]))
                               (mapcat
                                (fn [{:keys [point-estimate
                                             estimate-quantiles]}]
                                  (cons point-estimate
                                        (map :value estimate-quantiles))))
                               (vals (select-keys bootstrap
                                                  [:mean :variance])))
                    text      (pr-str on)]
                (is (= 8 (count (filter number? estimates))))
                (doseq [estimate estimates]
                  (is (not (str/includes? text (str estimate))))))))))
      (testing "shows the grid size as a setting without summaries"
        (is (some #{":n-points 64"}
                  (lines (analysis-graph/graph data) :kde)))))))
