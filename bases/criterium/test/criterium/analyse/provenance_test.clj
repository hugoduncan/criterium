(ns criterium.analyse.provenance-test
  (:require
   [clojure.test :refer [deftest is testing]]
   [criterium.analyse :as analyse]
   [criterium.analyse-test :refer [metrics-samples]]
   [criterium.analyse.digest-samples-test :refer [digest-samples]]
   [criterium.array :as arr]
   [criterium.benchmark :as benchmark]
   [criterium.domain :as domain]
   [criterium.domain.analysis :as domain-analysis]
   [criterium.test-utils :as tu]
   [criterium.util.helpers :as util]))

(def observations {[:elapsed-time] (vec (range 1 101))})

(defn- operations
  "The recorded operation and supplied options of each entry."
  [data ids]
  (into {}
        (map (fn [id]
               [id ((juxt :analysis :requested) (get-in data [id :provenance]))]))
        ids))

(deftest pipeline-test
  ;; Follow the inputs of two consumers of the same outlier classification.
  (let [logs {:id :logs}
        q {:id :q :samples-id :logs :quantiles [0.99]}
        bad {:samples-id :logs :quantiles-id :q :id :bad}
        summary {:id :summary :outliers-id :bad}
        histograms {:samples-id :logs :quantiles-id :q :outliers-id :bad}
        significance {:stats-id :summary :outliers-id :bad}
        plan [[:transform-log logs]
              [:quantiles q]
              [:outliers bad]
              [:stats summary]
              [:histogram histograms]
              [:outlier-significance significance]]
        data ((benchmark/->analyse plan) {:samples (metrics-samples observations 1)})
        record #(get-in data [% :provenance])]
    (is (= {:logs [:transform-log logs]
            :q [:quantiles q]
            :bad [:outliers bad]
            :summary [:stats summary]
            :histograms [:histogram histograms]
            :outlier-significance [:outlier-significance significance]}
           (operations data [:logs :q :bad :summary :histograms
                             :outlier-significance])))
    (is (= {:samples [:samples]} (:inputs (record :logs))))
    (is (= {:metric-ids [:elapsed-time] :quantiles [0.1 0.25 0.5 0.75 0.9 0.99]}
           (:options (record :q))))
    (is (= {:samples [:logs] :quantiles [:q]} (:inputs (record :bad))))
    (is (= :medcouple (get-in (record :bad) [:options :outlier-method])))
    (is (= {:samples [:samples] :outliers [:bad]} (:inputs (record :summary))))
    (is (= {:stats [:summary] :outliers [:bad]}
           (:inputs (record :outlier-significance))))
    (is (= {:samples [:logs] :quantiles [:q] :outliers [:bad]}
           (:inputs (record :histograms))))))

(deftest actual-inputs-test
  ;; Records describe what happened, not what the plan asked for.
  (let [data {:samples (digest-samples observations 1)}
        first-run ((analyse/stats) data)
        plan [:quantiles [:outliers {:outlier-method :medcouple}] :stats]
        result ((benchmark/->analyse plan) first-run)]
    (testing "an ignored digest method is not effective"
      (is (= :tukey
             (get-in result [:outliers :provenance :options :outlier-method]))))
    (testing "an absent optional input is not recorded"
      (is (= {:samples [:samples]}
             (get-in first-run [:stats :provenance :inputs]))))
    (testing "a replaced entry keeps its earlier provenance"
      (is (= (get-in first-run [:stats :provenance])
             (get-in result [:stats :provenance :previous]))))
    (testing "a skipped step leaves the data unchanged"
      (is (identical? data ((analyse/kde-stats) data))))))

(deftest histogram-test
  ;; Quantiles and outliers are present, but each method uses only some inputs.
  (let [values (update observations [:elapsed-time] conj 10000)
        record (fn [samples options]
                 (let [plan [:quantiles :outliers [:histogram options]]
                       data ((benchmark/->analyse plan) {:samples samples})]
                   (get-in data [:histograms :provenance])))]
    (testing "a digest keeps its outliers and has no method"
      (let [{:keys [inputs options]} (record (digest-samples values 1) {})]
        (is (= {:samples [:samples] :quantiles [:quantiles]} inputs))
        (is (= {:metric-ids [:elapsed-time]} options))))
    (testing "Knuth binning does not use the quantiles"
      (let [{:keys [inputs options]} (record (metrics-samples values 1)
                                             {:method :knuth})]
        (is (= {:samples [:samples] :outliers [:outliers]} inputs))
        (is (= {:metric-ids [:elapsed-time] :method :knuth :max-bins 50}
               options))))
    (testing "the default method uses every input"
      (let [{:keys [inputs options]} (record (metrics-samples values 1) {})]
        (is (= {:samples [:samples]
                :quantiles [:quantiles]
                :outliers [:outliers]}
               inputs))
        (is (= {:metric-ids [:elapsed-time] :method :freedman-diaconis}
               options))))))

(deftest correlation-and-tail-test
  ;; Secondary analyses should link to the chosen correlation result.
  (let [plan [[:autocorrelation {:id :acf :outlier-id :missing}]
              [:effective-sample-size-analysis {:autocorrelation-id :acf}]
              [:autocorrelation-classification {:autocorrelation-id :acf}]
              :tail-analysis :event-stats]
        data ((benchmark/->analyse plan) {:samples (metrics-samples observations 1)})]
    (is (= {:acf [:autocorrelation {:id :acf :outlier-id :missing}]
            :effective-sample-size [:effective-sample-size-analysis
                                    {:autocorrelation-id :acf}]
            :autocorrelation-classification [:autocorrelation-classification
                                             {:autocorrelation-id :acf}]
            :tail-analysis [:tail-analysis {}]
            :event-stats [:event-stats {}]}
           (operations data [:acf :effective-sample-size
                             :autocorrelation-classification
                             :tail-analysis :event-stats])))
    (doseq [id [:effective-sample-size :autocorrelation-classification]]
      (testing (str id)
        (is (= {:autocorrelation [:acf]} (get-in data [id :provenance :inputs])))))
    (doseq [id [:acf :tail-analysis :event-stats]]
      (testing (str id)
        (is (= {:samples [:samples]} (get-in data [id :provenance :inputs])))))
    (is (= 0.9 (get-in data [:tail-analysis :provenance :options :by-metric
                             [:elapsed-time] :threshold-quantile])))
    (is (= [0.99 0.999 0.9999]
           (get-in data [:tail-analysis :provenance :options
                         :high-quantiles])))))

(deftest explicit-tail-threshold-test
  ;; An explicit threshold overrides the quantile, which then has no effect.
  (let [data ((analyse/tail-analysis {:threshold 50})
              {:samples (metrics-samples observations 1)})
        options (get-in data [:tail-analysis :provenance :options
                              :by-metric [:elapsed-time]])]
    (is (= 50.0 (:threshold options)))
    (is (not (contains? options :threshold-quantile)))))

(deftest bootstrap-replay-test
  ;; Repeat the analysis after outlier removal with its generated seed.
  (let [values (update observations [:elapsed-time] conj 10000)
        data ((benchmark/->analyse [:quantiles [:outliers {:id :bad}]])
              {:samples (metrics-samples values 1)})
        entry (:bootstrap-stats ((analyse/bootstrap-stats {:outliers-id :bad}) data))
        {:keys [analysis options requested inputs]} (:provenance entry)
        replay (analyse/bootstrap-stats (assoc requested :seed (:seed options)))]
    (is (= [:bootstrap-stats {:outliers-id :bad}] [analysis requested]))
    (is (= {:samples [:samples] :outliers [:bad]} inputs))
    (is (= 100 (get-in options [:by-metric [:elapsed-time] :bootstrap-size])))
    (is (= [0.1 0.25 0.5 0.75 0.9] (:quantiles options)))
    (is (= [0.5 0.025 0.975] (:estimate-quantiles options)))
    (is (= 30 (:min-samples options)))
    (is (int? (:seed options)))
    (is (some? (:bootstrap entry)))
    (is (= (:bootstrap entry) (get-in (replay data) [:bootstrap-stats :bootstrap])))))

(deftest seeded-plan-test
  ;; Reusing the plan must restart the stream for every seeded invocation. The
  ;; data has a mode, so that each analysis has a random result to repeat.
  (let [values {[:elapsed-time] (tu/gaussian-samples 100 50.0 10.0 42)}
        data {:samples (metrics-samples values 1)}
        plan (fn [seed]
               (let [opts {:seed seed :n-bootstrap 10 :samples-id :samples}]
                 [[:kde (assoc opts :n-points 64)]
                  [:modes (assoc opts :max-modes 1)]
                  [:distribution-fit opts]
                  :kde-stats]))
        analyze (benchmark/->analyse (plan 42))
        a (analyze data)
        b (analyze data)
        other ((benchmark/->analyse (plan 43)) data)
        [[_ kde] [_ modes] [_ fit]] (plan 42)]
    (is (= {:kde [:kde kde]
            :modes [:modes modes]
            :distribution-fit [:distribution-fit fit]
            :kde-stats [:kde-stats {}]}
           (operations a [:kde :modes :distribution-fit :kde-stats])))
    (is (seq (get-in a [:modes :modes [:elapsed-time] :modes])))
    (doseq [[id key] [[:kde :kdes] [:modes :modes] [:distribution-fit :fits]]]
      (testing (str id)
        (is (= 42 (get-in a [id :provenance :options :seed])))
        (is (seq (get-in a [id key [:elapsed-time]])))
        (is (= (get-in a [id key]) (get-in b [id key])))
        (is (not= (get-in a [id key]) (get-in other [id key])))))
    (is (= 80 (get-in a [:distribution-fit :provenance :options :by-metric
                         [:elapsed-time] :bootstrap-size])))
    (is (seq (get-in a [:distribution-fit :fits [:elapsed-time] :parameter-cis])))
    (is (= {:samples [:samples] :kde [:kde]} (get-in a [:modes :provenance :inputs])))
    (is (= {:kde [:kde]} (get-in a [:kde-stats :provenance :inputs])))))

(deftest nested-trace-test
  ;; Preserve a nested allocation trace path without creating absent entries.
  (let [path [:capture :trace]
        plan (mapv #(vector % {:trace-id path})
                   [:allocation-summary :allocation-hotspots :allocation-by-type
                    :allocation-treemap])
        analyze (benchmark/->analyse plan)
        data (analyze (assoc-in {} path {:records []}))]
    (is (= {} (analyze {})))
    (is (= (into {} (map (fn [[id options]] [id [id options]])) plan)
           (operations data (map first plan))))
    (doseq [[id] plan]
      (testing (str id)
        (is (= {:trace path} (get-in data [id :provenance :inputs])))))
    (is (= {:limit 10 :order-by :bytes}
           (get-in data [:allocation-hotspots :provenance :options])))
    (is (= {:group-by :class→line→type :size-by :bytes :filter-by :all}
           (get-in data [:allocation-treemap :provenance :options])))))

(deftest call-tree-test
  ;; The call analyses can use a nonstandard root.
  (let [analyze (benchmark/->analyse [[:most-called {:call-tree-id :calls}]
                                      [:filter-calls {:call-tree-id :calls :max-depth 1}]])
        data (analyze {:calls {:method "main" :class "Root" :call-count 1}})]
    (is (= {:most-called [:most-called {:call-tree-id :calls}]
            :filtered [:filter-calls {:call-tree-id :calls :max-depth 1}]}
           (operations data [:most-called :filtered])))
    (doseq [id [:most-called :filtered]]
      (testing (str id)
        (is (= {:call-tree [:calls]} (get-in data [id :provenance :inputs])))))
    (is (= {:limit 20} (get-in data [:most-called :provenance :options])))
    (is (= {:max-depth 1} (get-in data [:filtered :provenance :options])))))

(deftest domain-test
  ;; The domain and the metric path inside each run are distinct inputs.
  (let [bench ((analyse/stats) {:samples (metrics-samples observations 1)})
        runs (domain/domain {:coord {:n 10} :data bench})
        path [:stats :elapsed-time :mean]
        extract {:domain-id :runs :metric-path path}
        comparison {:domain-id :runs :metric-path path :axis-key :n}
        grouped {:domain-id :runs :axis-key :n}
        analyze (domain-analysis/->domain-analyse
                 [[:domain-extract-fn extract]
                  [:domain-compare-fn comparison]
                  [:domain-group-by-fn grouped]])
        data (analyze {:runs runs})]
    (is (= {:extract [:domain-extract-fn extract]
            :comparison [:domain-compare-fn comparison]
            :grouped [:domain-group-by-fn grouped]}
           (operations data [:extract :comparison :grouped])))
    (doseq [id [:comparison :grouped]]
      (testing (str id)
        (is (= :n (get-in data [id :provenance :options :axis-key])))))
    (is (= [{:elapsed-time {:value [:stats :stats :elapsed-time :mean]}}]
           (get-in data [:comparison :provenance :options :by-run])))
    (doseq [id [:extract :comparison :grouped]]
      (testing (str id)
        (is (= {:domain [:runs]} (get-in data [id :provenance :inputs])))))
    (doseq [id [:extract :comparison]]
      (testing (str id)
        (is (= path (get-in data [id :provenance :options :metric-path])))))))

(deftest domain-fits-test
  ;; Both fits read a custom extract. The recorded models are the fitted ones.
  (let [run (fn [^long n]
              {:coord {:n n}
               :data ((analyse/stats)
                      {:samples (metrics-samples
                                 {[:elapsed-time] (vec (range n (+ n 10)))}
                                 1)})})
        runs (domain/domain (run 10) (run 20) (run 40) (run 80))
        fit {:extract-id :means :axis :n}
        analyze (domain-analysis/->domain-analyse
                 [[:domain-extract-fn {:id :means}]
                  [:domain-regression-fn fit]
                  [:domain-log-log-fn fit]])
        data (analyze {:domain runs})
        options (get-in data [:regression :provenance :options])]
    (is (= {:regression [:domain-regression-fn fit]
            :log-log [:domain-log-log-fn fit]}
           (operations data [:regression :log-log])))
    (doseq [id [:regression :log-log]]
      (testing (str id)
        (is (= {:extract [:means]} (get-in data [id :provenance :inputs])))
        (is (= :n (get-in data [id :provenance :options :axis])))))
    (is (= :aic (:selection-method options)))
    (is (seq (:models options)))
    (is (= (mapv :id (get-in data [:regression :regressions :elapsed-time
                                   :models]))
           (:models options)))))

(deftest comparison-box-plot-test
  ;; A comparison adds box-plot statistics with or without an axis.
  (let [stats ((analyse/stats) {:samples (metrics-samples observations 1)})
        bootstrap ((analyse/bootstrap-stats {:seed 42}) stats)
        runs (domain/domain {:coord {:n 1} :data bootstrap}
                            {:coord {:n 2} :data stats})
        box-plots (fn [step id]
                    (mapv #(get-in % [:elapsed-time :box-plot])
                          (get-in (step {:domain runs})
                                  [id :provenance :options :by-run])))]
    (doseq [options [{} {:axis-key :n}]]
      (testing (str "comparison with options " options)
        (is (= [[:bootstrap-stats :bootstrap :elapsed-time :quantiles] nil]
               (box-plots (domain-analysis/domain-compare-fn options)
                          :comparison)))))
    (testing "an extract has no box plot"
      (is (= [nil nil]
             (box-plots (domain-analysis/domain-extract-fn) :extract))))))

(defn- value-at
  "The display value at a recorded path. A one-shot path leads to an array."
  [data path]
  (let [raw (get-in data path)]
    (util/transform-sample->
     (if (number? raw) raw (first (arr/fold raw conj [])))
     (util/get-transforms data (first path)))))

(deftest domain-fallbacks-test
  ;; The three runs use different sources for the same metric.
  (let [sampled {:samples (metrics-samples observations 1)}
        stats ((analyse/stats) sampled)
        bootstrap ((analyse/bootstrap-stats {:seed 42}) stats)
        one {:samples (metrics-samples {[:elapsed-time] [42]} 1)}
        runs (domain/domain {:coord {:n 1} :data bootstrap}
                            {:coord {:n 2} :data stats}
                            {:coord {:n 3} :data one})
        analyze (domain-analysis/domain-extract-fn {:with-error-bounds true})
        data (analyze {:domain runs})
        sources (get-in data [:extract :provenance :options :by-run])]
    (is (= [[:bootstrap-stats :bootstrap :elapsed-time :quantiles 0.5 :point-estimate]
            [:stats :stats :elapsed-time :mean]
            [:samples :metric->values [:elapsed-time]]]
           (mapv #(get-in % [:elapsed-time :value]) sources)))
    (is (= (mapv (comp :value second)
                 (get-in data [:extract :metrics :elapsed-time :data]))
           (mapv #(value-at %1 (get-in %2 [:elapsed-time :value]))
                 [bootstrap stats one]
                 sources)))
    (is (= [:bootstrap-stats :bootstrap :elapsed-time :quantiles 0.5
            :estimate-quantiles]
           (get-in sources [0 :elapsed-time :bounds])))
    (is (= [:stats :stats :elapsed-time :mean-minus-3sigma]
           (get-in sources [1 :elapsed-time :lower])))
    (is (= [:stats :stats :elapsed-time :mean-plus-3sigma]
           (get-in sources [1 :elapsed-time :upper])))
    (is (= [:value] (keys (get-in sources [2 :elapsed-time]))))))
