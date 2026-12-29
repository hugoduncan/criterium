(ns criterium.analyse.provenance-test
  (:require
   [clojure.test :refer [deftest is]]
   [criterium.analyse :as analyse]
   [criterium.analyse-test :refer [metrics-samples]]
   [criterium.analyse.digest-samples-test :refer [digest-samples]]
   [criterium.benchmark :as benchmark]
   [criterium.domain :as domain]
   [criterium.domain.analysis :as domain-analysis]))

(def observations {[:elapsed-time] (vec (range 1 101))})

(deftest pipeline-test
  ;; Follow the inputs of two consumers of the same outlier classification.
  (let [q {:id :q :samples-id :logs :quantiles [0.99]}
        plan [[:transform-log {:id :logs}]
              [:quantiles q]
              [:outliers {:samples-id :logs :quantiles-id :q :id :bad}]
              [:stats {:outliers-id :bad}]
              [:histogram {:samples-id :logs :quantiles-id :q :outliers-id :bad}]]
        data ((benchmark/->analyse plan) {:samples (metrics-samples observations 1)})
        record #(get-in data [% :provenance])]
    (is (= {:samples [:samples]} (:inputs (record :logs))))
    (is (= q (:requested (record :q))))
    (is (= {:metric-ids [:elapsed-time] :quantiles [0.1 0.25 0.5 0.75 0.9 0.99]}
           (:options (record :q))))
    (is (= {:samples [:logs] :quantiles [:q]} (:inputs (record :bad))))
    (is (= :medcouple (get-in (record :bad) [:options :outlier-method])))
    (is (= {:samples [:samples] :outliers [:bad]} (:inputs (record :stats))))
    (is (= {:samples [:logs] :quantiles [:q] :outliers [:bad]}
           (:inputs (record :histograms))))))

(deftest actual-inputs-test
  ;; Do not report a missing optional entry or an ignored digest method.
  (let [data {:samples (digest-samples observations 1)}
        first-run ((analyse/stats) data)
        result ((benchmark/->analyse [:quantiles [:outliers {:outlier-method :medcouple}] :stats]) first-run)]
    (is (= :tukey (get-in result [:outliers :provenance :options :outlier-method])))
    (is (= {:samples [:samples]} (get-in first-run [:stats :provenance :inputs])))
    (is (= (get-in first-run [:stats :provenance]) (get-in result [:stats :provenance :previous])))
    (is (identical? data ((analyse/kde-stats) data)))))

(deftest correlation-and-tail-test
  ;; Secondary analyses should link to the chosen correlation result.
  (let [plan [[:autocorrelation {:id :acf :outlier-id :missing}]
              [:effective-sample-size-analysis {:autocorrelation-id :acf}]
              [:autocorrelation-classification {:autocorrelation-id :acf}]
              :tail-analysis :event-stats]
        data ((benchmark/->analyse plan) {:samples (metrics-samples observations 1)})]
    (doseq [id [:effective-sample-size :autocorrelation-classification]]
      (is (= {:autocorrelation [:acf]} (get-in data [id :provenance :inputs]))))
    (doseq [id [:acf :tail-analysis :event-stats]]
      (is (= {:samples [:samples]} (get-in data [id :provenance :inputs]))))
    (is (= 0.9 (get-in data [:tail-analysis :provenance :options :by-metric
                             [:elapsed-time] :threshold-quantile])))))

(deftest bootstrap-replay-test
  ;; Repeat the analysis after outlier removal with its generated seed.
  (let [values (update observations [:elapsed-time] conj 10000)
        data ((benchmark/->analyse [:quantiles [:outliers {:id :bad}]])
              {:samples (metrics-samples values 1)})
        entry (:bootstrap-stats ((analyse/bootstrap-stats {:outliers-id :bad}) data))
        {:keys [options requested inputs]} (:provenance entry)
        replay (analyse/bootstrap-stats (assoc requested :seed (:seed options)))]
    (is (= {:samples [:samples] :outliers [:bad]} inputs))
    (is (= 100 (get-in options [:by-metric [:elapsed-time] :bootstrap-size])))
    (is (= [0.1 0.25 0.5 0.75 0.9] (:quantiles options)))
    (is (= [0.5 0.025 0.975] (:estimate-quantiles options)))
    (is (= 30 (:min-samples options)))
    (is (int? (:seed options)))
    (is (some? (:bootstrap entry)))
    (is (= (:bootstrap entry) (get-in (replay data) [:bootstrap-stats :bootstrap])))))

(deftest seeded-plan-test
  ;; Reusing the plan must restart the stream for every seeded invocation.
  (let [opts {:seed 42 :n-bootstrap 10 :samples-id :samples}
        plan [[:kde (assoc opts :n-points 64)]
              [:modes (assoc opts :max-modes 1)]
              [:distribution-fit opts] :kde-stats]
        analyze (benchmark/->analyse plan)
        data {:samples (metrics-samples observations 1)}
        a (analyze data)
        b (analyze data)]
    (doseq [[id key] [[:kde :kdes] [:modes :modes] [:distribution-fit :fits]]]
      (is (= 42 (get-in a [id :provenance :options :seed])))
      (is (seq (get-in a [id key [:elapsed-time]])))
      (is (= (get-in a [id key]) (get-in b [id key]))))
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
    (doseq [[id] plan]
      (is (= {:trace path} (get-in data [id :provenance :inputs]))))
    (is (= {:limit 10 :order-by :bytes}
           (get-in data [:allocation-hotspots :provenance :options])))
    (is (= :all (get-in data [:allocation-treemap :provenance :options :filter-by])))))

(deftest call-tree-test
  ;; The call analyses can use a nonstandard root.
  (let [analyze (benchmark/->analyse [[:most-called {:call-tree-id :calls}]
                                      [:filter-calls {:call-tree-id :calls :max-depth 1}]])
        data (analyze {:calls {:method "main" :class "Root" :call-count 1}})]
    (doseq [id [:most-called :filtered]]
      (is (= {:call-tree [:calls]} (get-in data [id :provenance :inputs]))))
    (is (= {:limit 20} (get-in data [:most-called :provenance :options])))
    (is (= {:max-depth 1} (get-in data [:filtered :provenance :options])))))

(deftest domain-test
  ;; The domain and the metric path inside each run are distinct inputs.
  (let [bench ((analyse/stats) {:samples (metrics-samples observations 1)})
        runs (domain/domain {:coord {:n 10} :data bench})
        path [:stats :elapsed-time :mean]
        analyze (domain-analysis/->domain-analyse
                 [[:domain-extract-fn {:domain-id :runs :metric-path path}]
                  [:domain-compare-fn {:domain-id :runs :metric-path path :axis-key :n}]
                  [:domain-group-by-fn {:domain-id :runs :axis-key :n}]])
        data (analyze {:runs runs})]
    (doseq [id [:extract :comparison :grouped]]
      (is (= {:domain [:runs]} (get-in data [id :provenance :inputs]))))
    (doseq [id [:extract :comparison]]
      (is (= path (get-in data [id :provenance :options :metric-path]))))))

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
    (is (= :estimate-quantiles (last (get-in sources [0 :elapsed-time :bounds]))))
    (is (= :mean-minus-3sigma (last (get-in sources [1 :elapsed-time :lower]))))
    (is (= [:value] (keys (get-in sources [2 :elapsed-time]))))))
