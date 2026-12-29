(ns criterium.analyse.provenance-test
  (:require
   [clojure.test :refer [deftest is]]
   [criterium.analyse :as analyse]
   [criterium.analyse.digest-samples-test :refer [digest-samples]]
   [criterium.analyse-test :refer [metrics-samples]]
   [criterium.benchmark :as benchmark]))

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
  (let [data {:samples (metrics-samples observations 1)
              :bad {:outliers {:elapsed-time {:outliers {1 :high-mild}}}}}
        entry (:bootstrap-stats ((analyse/bootstrap-stats {:outliers-id :bad}) data))
        {:keys [options requested inputs]} (:provenance entry)
        replay (analyse/bootstrap-stats (assoc requested :seed (:seed options)))]
    (is (= {:samples [:samples] :outliers [:bad]} inputs))
    (is (= 99 (get-in options [:by-metric [:elapsed-time] :bootstrap-size])))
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
    (is (seq (get-in a [:distribution-fit :fits [:elapsed-time] :parameter-cis])))
    (is (= {:samples [:samples] :kde [:kde]} (get-in a [:modes :provenance :inputs])))
    (is (= {:kde [:kde]} (get-in a [:kde-stats :provenance :inputs])))))
