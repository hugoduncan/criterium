(ns criterium.schema.instrument-test
  "Tests for malli instrumentation of criterium public API.
  Verifies that instrument!/unstrument! work correctly and that
  invalid inputs produce useful validation errors."
  (:require
   [clojure.test :refer [deftest is testing]]
   [criterium.bench :as bench]
   [criterium.collector-configs :as configs]
   [criterium.sampled-fn :as sampled-fn]
   [criterium.sampler :as sampler]
   [criterium.schema-test :as fixtures]
   [criterium.schema.instrument :as inst]
   [criterium.util.helpers :as helpers]))

;;; Helper to run tests with clean instrumentation state

(defmacro with-clean-instrumentation
  "Runs body with instrumentation initially disabled, then restores the
  previous state, even if body changes it or throws."
  [& body]
  `(let [active?# (inst/instrumented? #'helpers/stats)]
     (inst/unstrument!)
     (try
       ~@body
       (finally
         (if active?# (inst/instrument!) (inst/unstrument!))))))

(defmacro with-preserved-instrumentation
  "Runs body with instrumentation enabled, then restores the previous state.
  Unlike with-clean-instrumentation, body starts with instrumentation on."
  [& body]
  `(let [active?# (inst/instrumented? #'helpers/stats)]
     (when-not active?# (inst/instrument!))
     (try
       ~@body
       (finally
         (when-not active?# (inst/unstrument!))))))

;;; Instrumentation helper tests

(deftest with-clean-instrumentation-test
  ;; The Kaocha hook enables instrumentation once for the whole run, so a test
  ;; that leaves it disabled removes validation from the tests that follow.
  (let [active? #(inst/instrumented? #'helpers/stats)
        initial (active?)]
    (try
      (doseq [[state set-state!] [[true inst/instrument!]
                                  [false inst/unstrument!]]]
        (testing (str "with instrumentation initially " (if state "on" "off"))
          (set-state!)
          (with-clean-instrumentation
            (is (false? (active?)) "Body should start uninstrumented")
            (inst/instrument!))
          (is (= state (active?)) "Should restore the state after the body")
          (set-state!)
          (is (thrown? clojure.lang.ExceptionInfo
                       (with-clean-instrumentation
                         (throw (ex-info "body" {})))))
          (is (= state (active?)) "Should restore the state after a throw")))
      (finally
        (if initial (inst/instrument!) (inst/unstrument!))))))

;;; instrument! tests

(deftest instrument!-test
  ;; Tests that instrument! enables malli validation on criterium.bench
  ;; functions and returns the instrumented vars.
  (testing "instrument!"
    (testing "returns collection of instrumented vars"
      (with-clean-instrumentation
        (let [result (inst/instrument!)]
          (is (seq result) "Should return non-empty collection")
          (is (every? var? result) "Should contain vars"))))
    (testing "includes criterium.bench vars"
      (with-clean-instrumentation
        (let [result (set (inst/instrument!))]
          (is (contains? result #'bench/set-default-viewer!))
          (is (contains? result #'bench/default-viewer)))))
    (testing "is idempotent"
      (with-clean-instrumentation
        (let [first-result (set (inst/instrument!))
              second-result (set (inst/instrument!))]
          (is (= first-result second-result)))))))

;;; unstrument! tests

(deftest unstrument!-test
  ;; Tests that unstrument! disables malli validation and returns
  ;; the unstrumented vars.
  (testing "unstrument!"
    (testing "returns collection of unstrumented vars"
      (with-clean-instrumentation
        (inst/instrument!)
        (let [result (inst/unstrument!)]
          (is (seq result) "Should return non-empty collection")
          (is (every? var? result) "Should contain vars"))))
    (testing "can be called when not instrumented"
      (with-clean-instrumentation
        (let [result (inst/unstrument!)]
          (is (coll? result) "Should return collection"))))))

;;; Validation error tests

(deftest validation-error-test
  ;; Tests that instrumented functions throw validation errors with
  ;; useful messages when given invalid inputs.
  (testing "validation errors"
    (with-clean-instrumentation
      (inst/instrument!)
      (testing "set-default-viewer! rejects non-keyword"
        (is (thrown-with-msg?
             clojure.lang.ExceptionInfo
             #":malli.core/invalid-input"
             (bench/set-default-viewer! "not-a-keyword"))))
      (testing "set-default-viewer! rejects nil"
        (is (thrown-with-msg?
             clojure.lang.ExceptionInfo
             #":malli.core/invalid-input"
             (bench/set-default-viewer! nil))))
      (testing "error contains schema information in :data"
        (try
          (bench/set-default-viewer! 123)
          (is false "Expected exception")
          (catch clojure.lang.ExceptionInfo e
            (let [ex-data (ex-data e)
                  inner-data (:data ex-data)]
              (is (contains? inner-data :schema)
                  (str "Expected :schema in :data, got: " (keys inner-data)))
              (is (contains? inner-data :args)
                  (str
                   "Expected :args in :data, got: "
                   (keys inner-data))))))))))

;;; Valid input tests

(deftest valid-input-test
  ;; Tests that instrumented functions work correctly with valid inputs.
  (testing "valid inputs"
    (with-clean-instrumentation
      (inst/instrument!)
      (testing "set-default-viewer! accepts keyword"
        (let [original (bench/default-viewer)]
          (bench/set-default-viewer! :print)
          (is (= :print (bench/default-viewer)))
          (bench/set-default-viewer! original)))
      (testing "default-viewer returns keyword"
        (is (keyword? (bench/default-viewer))))
      (testing "last-bench returns nil or map"
        (let [result (bench/last-bench)]
          (is (or (nil? result) (map? result))))))))

;;; instrumented? tests

(deftest instrumented?-test
  ;; Tests that instrumented? correctly detects instrumentation state.
  (testing "instrumented?"
    (testing "returns false when not instrumented"
      (with-clean-instrumentation
        (is (false? (inst/instrumented? #'bench/analyze)))))
    (testing "returns true when instrumented"
      (with-clean-instrumentation
        (inst/instrument!)
        (is (true? (inst/instrumented? #'bench/analyze)))))
    (testing "returns false after unstrument!"
      (with-clean-instrumentation
        (inst/instrument!)
        (inst/unstrument!)
        (is (false? (inst/instrumented? #'bench/analyze)))))))

(deftest batch-validation-test
  ;; Only raw samples require a batch. Check the actual instrumented helpers.
  (with-preserved-instrumentation
    (doseq [[accessor entry expected required?]
            [[#'helpers/metric->values fixtures/valid-metrics-samples-map :metric->values true]
             [#'helpers/metric->values
              (assoc fixtures/valid-metrics-samples-map
                     :type :criterium/collected-metrics-samples)
              :metric->values true]
             [#'helpers/metric->digest fixtures/valid-digest-samples-map :metric->digest false]
             [#'helpers/->stats-map fixtures/valid-stats-map identity false]
             [#'helpers/stats fixtures/valid-stats-map :stats false]]
            batch [:absent nil 2 0 -1 1.5]]
      (testing (str accessor " " (:type entry) " batch " batch)
        (let [input (if (= :absent batch)
                      (dissoc entry :batch-size)
                      (assoc entry :batch-size batch))]
          (if (or (= 2 batch) (and (not required?) (nil? (:batch-size input))))
            (is (= (expected input) (accessor input)))
            (is (thrown-with-msg? clojure.lang.ExceptionInfo
                                  #":malli.core/invalid-input"
                                  (accessor input)))))))))

(defn- sampled-calls
  [n]
  (let [sample (sampled-fn/sample-fn #(System/nanoTime)
                                     configs/default-collector-config)]
    (dotimes [_ n] (sample))
    (sampler/samples-map sample)))

(deftest selected-batch-test
  ;; Unbatched calls reach stats and the view. Invalid selected batches are
  ;; rejected. Invalid default samples do not affect a custom source.
  (let [calls (sampled-calls 32)
        raw fixtures/valid-metrics-samples-map
        analyze (fn [step entry]
                  (bench/analyze [[step {:samples-id :calls :id :derived}]]
                                 {:calls entry :samples (assoc raw :batch-size 0)}))]
    (with-preserved-instrumentation
      (is (inst/instrumented? #'helpers/->stats-map))
      (is (inst/instrumented? #'helpers/stats))
      (testing "unbatched sampled calls"
        (is (empty? (select-keys calls [:batch-size :num-samples])))
        (let [data (bench/analyze [[:stats {:samples-id :calls :id :derived}]
                                   [:quantiles {:samples-id :calls}]
                                   [:outliers {:samples-id :calls}]]
                                  {:calls calls :samples (assoc raw :batch-size 0)})
              entry (:derived data)]
          (is (nil? (:batch-size entry)))
          (is (== 32 (get-in (helpers/stats entry) [:elapsed-time :n])))
          (is (== 32 (get-in data [:outliers :num-samples])))
          (with-out-str
            (is (identical? data (bench/view [:outlier-counts] :print data))))))
      (doseq [[step source invalid] [[:stats raw [:absent nil 0 -1 1.5]]
                                     [:transform-log calls [0 -1 1.5]]]]
        (testing (str step " checks the selected batch before analysis")
          (is (:derived (analyze step (assoc source :batch-size 2))))
          (doseq [batch invalid]
            (let [entry (if (= :absent batch)
                          (dissoc source :batch-size)
                          (assoc source :batch-size batch))]
              (is (thrown-with-msg? clojure.lang.ExceptionInfo
                                    #":malli.core/invalid-input"
                                    (analyze step entry))
                  (str "batch " batch)))))))))
