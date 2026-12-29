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
