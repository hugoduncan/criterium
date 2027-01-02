(ns criterium.analyse.metrics-samples
  (:require
   [criterium.analyse.methods :as methods]
   [criterium.array :as arr]
   criterium.array.interfaces
   [criterium.collect-plan :as collect-plan]
   [criterium.random.interface :as random]
   [criterium.stats.autocorrelation :as autocorrelation]
   [criterium.stats.core :as core]
   [criterium.stats.histogram :as histogram]
   [criterium.stats.kde :as kde]
   [criterium.stats.mle :as mle]
   [criterium.stats.moment-match :as moment-match]
   [criterium.stats.outliers :as outliers]
   [criterium.stats.probability :as probability]
   [criterium.stats.sampling :as sampling]
   [criterium.stats.tail :as tail]
   [criterium.util.helpers :as util]
   [criterium.util.invariant :refer [have]]
   [criterium.util.sampled-stats :as sampled-stats]))

(def ^:private metrics-samples-keys
  "Keys for :criterium/metrics-samples type, used for select-keys."
  #{:type
    :transform
    :source-id
    :metric->values
    :num-samples
    :batch-size
    :metrics-defs
    :expr-value})

(derive :criterium/collected-metrics-samples :criterium/metrics-samples)

(defmethod methods/transform :criterium/metrics-samples
  [metrics-samples metric-configs f inv-f _options]
  (let [metric->values (util/metric->values metrics-samples)
        metric->values' (reduce
                         (fn x-path [result path]
                           (assoc
                            result
                            path
                            (arr/dmap (metric->values path) f)))
                         {}
                         (mapv :path metric-configs))]
    (->
     (select-keys
      metrics-samples
      (disj metrics-samples-keys :metrics-defs))
     (merge
      {:metric->values metric->values'
       :transform {:sample-> inv-f :->sample f}}))))

(defmethod methods/quantiles :criterium/metrics-samples
  [metrics-samples metric-configs options]
  (let [quantiles (sampled-stats/quantiles
                   (util/metric->values metrics-samples)
                   metric-configs
                   options)]
    {:type :criterium/quantiles
     :quantiles quantiles
     :transform collect-plan/identity-transforms}))

(defn outlier-count
  [low-severe low-mild high-mild high-severe]
  {:low-severe low-severe
   :low-mild low-mild
   :high-mild high-mild
   :high-severe high-severe})

(defn classifier
  [[^double low-severe ^double low-mild ^double high-mild ^double high-severe]]
  (fn [^double x i]
    (when-not (<= low-mild x high-mild)
      [i (cond
           (<= x low-severe) :low-severe
           (< low-severe x low-mild) :low-mild
           (> high-severe x high-mild) :high-mild
           (>= x high-severe) :high-severe)])))

(defn samples-outliers
  "Compute outliers for each metric.
  Returns a map with thresholds, outliers, outlier-counts, outlier-method,
  and (for medcouple method) medcouple for each metric path.

  Options:
    :outlier-method - :medcouple (default) or :tukey
                      :medcouple uses the adjusted boxplot method accounting for
                      skewness via medcouple statistic
                      :tukey uses Tukey's symmetric 1.5×IQR whiskers"
  [metric-configs all-quantiles samples options]
  (let [outlier-method (get options :outlier-method)
        use-medcouple? (not= outlier-method :tukey)]
    (reduce
     (fn sample-m [result metric-config]
       (let [path (:path metric-config)
             quantiles (have map? (get-in all-quantiles path)
                             {:all-quantiles all-quantiles})
             q1 (get quantiles 0.25)
             q3 (get quantiles 0.75)
             sample-values (get samples path)
             sorted-samples (arr/sorted sample-values)
             mc (when use-medcouple?
                  (outliers/medcouple sorted-samples))
             thresholds (if use-medcouple?
                          (outliers/adjusted-boxplot-outlier-thresholds
                           q1
                           q3
                           mc)
                          (outliers/boxplot-outlier-thresholds q1 q3))
             actual-method (if use-medcouple? :medcouple :tukey)
             classifier (classifier thresholds)
             outliers (when (apply not= thresholds)
                        (arr/indexed-dfold
                         sample-values
                         (fn [m ^long i ^double v]
                           (if-let [[idx class] (classifier v i)]
                             (assoc m idx class)
                             m))
                         {}))
             outlier-counts (reduce-kv
                             (fn [counts _i v]
                               (update counts v inc))
                             (outlier-count 0 0 0 0)
                             outliers)]
         (update-in result path
                    assoc
                    :thresholds thresholds
                    :outliers outliers
                    :outlier-counts outlier-counts
                    :outlier-method actual-method
                    :medcouple mc)))
     {}
     metric-configs)))

(defmethod methods/outliers :criterium/metrics-samples
  [metrics-samples all-quantiles metric-configs options]
  (let [outliers (samples-outliers
                  metric-configs
                  (util/quantiles all-quantiles)
                  (util/metric->values metrics-samples)
                  options)]
    {:type :criterium/outliers
     :outliers outliers
     :num-samples (:num-samples metrics-samples)
     :transform collect-plan/identity-transforms}))

(defmethod methods/stats :criterium/metrics-samples
  [metrics-samples outliers metric-configs options]
  (let [metric->values (util/metric->values metrics-samples)
        stats (sampled-stats/sample-stats
               metric->values
               (when outliers (util/outliers outliers))
               metric-configs
               options)]
    {:type :criterium/stats
     :stats stats
     :transform collect-plan/identity-transforms}))

;;; KDE-based statistics

(defn- trapezoidal-integrate
  "Numerical integration using the trapezoidal rule.
  f-values is a sequence of function values at evenly spaced grid points.
  grid is the x-coordinates of those points.
  Returns the integral estimate."
  ^double [grid f-values]
  (let [n (count grid)]
    (if (< n 2)
      0.0
      (loop [i 1
             sum 0.0]
        (if (< i n)
          (let [x0 (double (nth grid (dec i)))
                x1 (double (nth grid i))
                f0 (double (nth f-values (dec i)))
                f1 (double (nth f-values i))
                dx (- x1 x0)]
            (recur (inc i) (+ sum (* 0.5 dx (+ f0 f1)))))
          sum)))))

(defn- kde-mean
  "Compute density-weighted mean: ∫ x·f(x) dx / ∫ f(x) dx.
  mass is the integral of the density over the grid."
  ^double [grid density ^double mass]
  (let [xf (mapv * grid density)]
    (/ (trapezoidal-integrate grid xf) mass)))

(defn- kde-variance
  "Compute density-weighted variance: ∫ (x-μ)²·f(x) dx / ∫ f(x) dx.
  Requires mean and mass to be pre-computed."
  ^double [grid density ^double mean ^double mass]
  (let [sq-dev (mapv (fn [^double x ^double f]
                       (let [d (- x mean)]
                         (* d d f)))
                     grid density)]
    (/ (trapezoidal-integrate grid sq-dev) mass)))

(defn- kde-stats-for-metric
  "Compute standard statistics from a KDE density estimate for a single metric.
  Returns the same structure as sample-based stats.

  The grid can cut the tails of the density, thus its mass there can be less
  than 1. The mean and variance are those of the density on the grid."
  [kde-data]
  (let [{:keys [grid density n]} kde-data
        mass (trapezoidal-integrate grid density)
        mean (kde-mean grid density mass)
        variance (kde-variance grid density mean mass)
        min-val (double (first grid))
        max-val (double (last grid))
        three-sigma (* 3.0 (Math/sqrt variance))]
    {:mean mean
     :variance variance
     :min-val min-val
     :max-val max-val
     :mean-plus-3sigma (+ mean three-sigma)
     :mean-minus-3sigma (- mean three-sigma)
     :n n}))

(defmethod methods/stats :criterium/kde
  [kde-map _outliers metric-configs _options]
  (let [kdes (:kdes kde-map)
        stats (reduce
               (fn [result metric-config]
                 (let [p (:path metric-config)
                       kde-data (get kdes p)]
                   (if kde-data
                     (assoc-in result p (kde-stats-for-metric kde-data))
                     result)))
               {}
               metric-configs)]
    {:type :criterium/stats
     :stats stats
     :transform (:transform kde-map)}))

(defmethod methods/event-stats :criterium/metrics-samples
  [metrics-samples metrics-defs _options]
  (let [metric->values (util/metric->values metrics-samples)
        event-stats (sampled-stats/event-stats
                     metrics-defs
                     metric->values)]
    {:type :criterium/event-stats
     :event-stats event-stats
     :batch-size (:batch-size metrics-samples)
     :transform collect-plan/identity-transforms}))

(defn- remove-outliers
  "Removes samples at outlier indices. Returns a DoubleArray."
  [samples outliers]
  (arr/filter-indices samples (set (keys outliers))))

(defn histogram
  [metric->values quantiles outliers metric-config options]
  (try
    (let [p (:path metric-config)
          iqr (when-let [qs (get-in quantiles p)]
                (- (double (get qs 0.75)) (double (get qs 0.25))))
          samples (metric->values p)
          outliers (get-in outliers p)
          samples (if-let [ols (:outliers outliers)]
                    (remove-outliers samples ols)
                    samples)
          ;; Build histogram options from analysis options
          hist-opts (cond-> {}
                      (:method options)   (assoc :method (:method options))
                      (:max-bins options) (assoc :max-bins (:max-bins options))
                      ;; For freedman-diaconis, pass IQR if available
                      (and (not= :knuth (:method options)) iqr)
                      (assoc :iqr iqr))]
      ;; Histogram accepts typed arrays directly
      (histogram/histogram samples hist-opts))
    (catch clojure.lang.ExceptionInfo e
      (let [data (ex-data e)]
        (when-not (#{:histogram/no-values :histogram/same-values}
                   (:error data))
          (throw e))))))

(defmethod methods/histogram :criterium/metrics-samples
  [metrics-samples quantiles outliers metric-configs options]
  (let [histograms (->> metric-configs
                        (mapv
                         (juxt :path
                               #(histogram
                                 (util/metric->values metrics-samples)
                                 (util/quantiles quantiles)
                                 (util/outliers outliers)
                                 %
                                 options)))
                        (filterv (comp some? second))
                        (into {}))]
    {:type :criterium/histogram
     :histograms histograms
     :transform collect-plan/identity-transforms}))

(defn kde-for-metric
  "Compute KDE for a single metric's samples, filtering outliers if present."
  [metric->values outliers metric-config options]
  (try
    (let [p (:path metric-config)
          samples-arr (metric->values p)
          outliers (get-in outliers p)
          samples-arr (if-let [ols (:outliers outliers)]
                        (remove-outliers samples-arr ols)
                        samples-arr)]
      (when (pos? (arr/length samples-arr))
        (kde/kde samples-arr options)))
    (catch clojure.lang.ExceptionInfo e
      (let [data (ex-data e)]
        (when-not (#{:kde/no-data :kde/constant-data} (:error data))
          (throw e))))))

(defmethod methods/kde :criterium/metrics-samples
  [metrics-samples outliers metric-configs options]
  (let [metric->values (util/metric->values metrics-samples)
        outliers (when outliers (util/outliers outliers))
        kdes (->> metric-configs
                  (mapv
                   (juxt :path
                         #(kde-for-metric metric->values outliers % options)))
                  (filterv (comp some? second))
                  (into {}))]
    (when (seq kdes)
      {:type :criterium/kde
       :kdes kdes
       :transform collect-plan/identity-transforms})))

(defn modes-for-metric
  "Compute modes with statistical validation for a single metric.

  Takes KDE output and raw samples, runs multimodality test for k=1 up
  to max-modes, and computes confidence intervals for detected modes.

  Uses early stopping: stops testing k values once p-value >=
  alpha (fail to reject H0: at most k modes). Higher k values would also
  fail to reject, so testing them is unnecessary.

  Options:
  - :method - test method, :acr (default) or :silverman
  - :mode-method - mode finding method:
    - :isj (default) - find modes from KDE density at ISJ bandwidth
    - :critical - find modes at critical bandwidth for validated k modes
  - :max-modes, :n-bootstrap, :alpha, :n-points - as usual"
  [kde-data samples-arr outliers metric-config options]
  (try
    (let [{:keys [grid density bandwidth]}          kde-data
          {:keys [max-modes n-bootstrap alpha n-points method mode-method
                  rng-factory]
           :or   {max-modes   5    n-bootstrap 200 alpha 0.05 n-points 512
                  method      :acr mode-method :isj
                  rng-factory random/make-well-rng-1024a}} options
          max-modes                                 (long max-modes)
          alpha                                     (double alpha)
          test-fn
          (case method
            :acr       kde/acr-test
            :silverman kde/silverman-test)
          p                                         (:path metric-config)
          ;; Filter outliers from samples
          outliers-data                             (get-in outliers p)
          samples-arr
          (if-let [ols (:outliers outliers-data)]
            (remove-outliers samples-arr ols)
            samples-arr)
          ;; Find modes from existing KDE density (for initial mode count)
          grid-arr                                  (double-array grid)
          density-arr                               (double-array density)
          all-modes                                 (kde/find-modes
                                                     grid-arr
                                                     density-arr)
          n-all-modes                               (long (count all-modes))
          max-k-to-test                             (min max-modes n-all-modes)
          ;; Run multimodality test for each k from 1 up to max-k-to-test
          ;; Use early stopping: once p-value >= alpha, we've found our
          ;; validated-k.
          ;; Compute critical bandwidths incrementally: h_k < h_{k-1}, so use
          ;; previous bandwidth as upper bound for faster binary search
          {:keys [test-results validated-k]}
          (loop [k           1
                 results     {}
                 prev-h-crit nil]
            (if (> k max-k-to-test)
              ;; Tested all k values without finding one where H0 is not
              ;; rejected
              {:test-results results :validated-k n-all-modes}
              (let [;; Compute critical bandwidth with tighter upper bound from
                    ;; prev
                    h-crit      (kde/critical-bandwidth
                                 samples-arr
                                 k
                                 (cond-> {:n-points n-points}
                                   prev-h-crit (assoc :h-max prev-h-crit)))
                    ;; Run test with pre-computed bandwidth
                    test-result (test-fn samples-arr k
                                         {:n-bootstrap               n-bootstrap
                                          :n-points                  n-points
                                          :alpha                     alpha
                                          :rng-factory               rng-factory
                                          :cached-critical-bandwidth h-crit})
                    results'    (assoc results k test-result)]
                (if (>= (double (:p-value test-result)) alpha)
                  ;; Early stopping: fail to reject H0: at most k modes
                  ;; This is the validated number of modes
                  {:test-results results' :validated-k k}
                  ;; Continue testing higher k, using h-crit as upper bound
                  (recur (inc k) results' h-crit)))))
          ;; Get mode locations based on mode-method
          {:keys [modes-with-ci mode-bandwidth antimodes]}
          (case mode-method
            :critical
            ;; Use critical bandwidth to find modes
            ;; Reuse bandwidth from test results if available
            (let [cached-h      (get-in
                                 test-results
                                 [validated-k :critical-bandwidth])
                  locate-result (kde/locate-modes
                                 samples-arr
                                 validated-k
                                 (cond-> {:n-points n-points}
                                   cached-h (assoc
                                             :cached-critical-bandwidth
                                             cached-h)))
                  h-crit        (:critical-bandwidth locate-result)
                  ;; Build mode CIs at critical bandwidth
                  [sample-min sample-max]
                  (arr/dfold samples-arr
                             (fn [acc ^double v]
                               (let [[^double mn ^double mx] acc]
                                 [(min mn v) (max mx v)]))
                             [Double/POSITIVE_INFINITY
                              Double/NEGATIVE_INFINITY])
                  sample-min    (double sample-min)
                  sample-max    (double sample-max)
                  sample-range  (- sample-max sample-min)
                  grid-step     (/ sample-range (double (dec (long n-points))))
                  crit-grid     (double-array (range sample-min
                                                     (+ sample-max 0.1)
                                                     grid-step))
                  modes-ci      (kde/mode-confidence-intervals
                                 samples-arr h-crit crit-grid validated-k
                                 {:n-bootstrap n-bootstrap
                                  :alpha       alpha
                                  :rng-factory rng-factory})]
              {:modes-with-ci  modes-ci
               :mode-bandwidth h-crit
               :antimodes      (:antimodes locate-result)})

            ;; :isj - use existing KDE density from ISJ bandwidth
            {:modes-with-ci  (kde/mode-confidence-intervals
                              samples-arr bandwidth grid-arr validated-k
                              {:n-bootstrap n-bootstrap
                               :alpha       alpha
                               :rng-factory rng-factory})
             :mode-bandwidth bandwidth
             :antimodes      nil})
          ;; Mark significance based on test results
          ;; For ACR, all validated modes are significant by construction
          ;; (validated-k is the number of modes supported by the test)
          modes-with-significance
          (if (= method :acr)
            (mapv #(assoc % :significant? true) modes-with-ci)
            ;; For Silverman, use per-k p-value check
            (vec (map-indexed
                  (fn [i mode]
                    (let [k            (inc (long i))
                          test-result  (get test-results k)
                          significant? (and
                                        test-result
                                        (< (double (:p-value test-result))
                                           alpha))]
                      (assoc mode :significant? significant?)))
                  modes-with-ci)))]
      (cond-> {:modes modes-with-significance
               :n-modes validated-k
               :test-results
               {:method              method
                :k-tested            (vec (sort (keys test-results)))
                :p-values            (into
                                      {}
                                      (map
                                       (fn [[k v]] [k (:p-value v)])
                                       test-results))
                :critical-bandwidths (into
                                      {}
                                      (map
                                       (fn [[k v]]
                                         [k (:critical-bandwidth v)])
                                       test-results))
                :excess-mass         (when (= method :acr)
                                       (into
                                        {}
                                        (map
                                         (fn [[k v]] [k (:excess-mass v)])
                                         test-results)))}}
        ;; Include mode-method and mode-bandwidth when using critical
        (= mode-method :critical) (assoc :mode-method :critical
                                         :mode-bandwidth mode-bandwidth
                                         :antimodes antimodes)))
    (catch Exception e
      (when-not (#{:kde/no-data :kde/constant-data}
                 (:error (ex-data e)))
        (throw e)))))

(defmethod methods/modes :criterium/kde
  [kde-map samples outliers metric-configs options]
  (let [kdes (:kdes kde-map)
        metric->values (util/metric->values samples)
        outliers (when outliers (util/outliers outliers))
        modes-results
        (->> metric-configs
             (mapv
              (fn [metric-config]
                (let [p (:path metric-config)
                      kde-data (get kdes p)
                      sample-values (metric->values p)]
                  (when (and kde-data sample-values)
                    [p (modes-for-metric kde-data sample-values outliers
                                         metric-config options)]))))
             (filterv (comp some? second))
             (into {}))]
    (when (seq modes-results)
      {:type :criterium/modes
       :modes modes-results
       :transform (:transform kde-map)})))

;;; Distribution Fitting

(def all-distributions
  "All distributions supported for fitting."
  #{:gamma :lognormal :inverse-gaussian :weibull})

(def ^:private distribution-num-params
  "Number of parameters for each distribution (for AIC/BIC)."
  {:gamma 2
   :lognormal 2
   :inverse-gaussian 2
   :weibull 2})

(defn- fit-distribution
  "Fit a single distribution to samples using MLE.
  Returns {:params {...} :log-likelihood ... :error ...} or nil on failure."
  [dist samples]
  (try
    (case dist
      :gamma (mle/gamma-mle samples)
      :lognormal (mle/lognormal-mle samples)
      :inverse-gaussian (mle/inverse-gaussian-mle samples)
      :weibull (mle/weibull-mle samples))
    (catch Exception e
      {:error (.getMessage e)})))

(defn- make-cdf-fn
  "Create a CDF function for the given distribution and parameters."
  [dist params]
  (case dist
    :gamma (probability/gamma-cdf (:shape params) (:scale params))
    :lognormal (probability/lognormal-cdf (:mu params) (:sigma params))
    :inverse-gaussian (probability/inverse-gaussian-cdf
                       (:mu params)
                       (:lambda params))
    :weibull (probability/weibull-cdf (:shape params) (:scale params))))

(defn- compute-gof-tests
  "Compute goodness-of-fit tests (K-S and CvM) for fitted distribution."
  [samples cdf-fn]
  {:ks-test (probability/ks-test samples cdf-fn)
   :cvm-test (probability/cvm-test samples cdf-fn)})

(defn- compute-information-criteria
  "Compute AIC, BIC, and AICc for a fitted model."
  [dist n log-likelihood]
  (let [k (long (get distribution-num-params dist 2))
        n (long n)]
    {:aic (probability/aic k log-likelihood)
     :bic (probability/bic k n log-likelihood)
     :aicc (when (> n (inc k))
             (probability/aicc k n log-likelihood))}))

(defn parameter-sample-size
  "Number of observations per parameter bootstrap replicate."
  ^long [^long n]
  (max 50 (long (* n 0.8))))

(defn- bootstrap-parameter-ci
  "Bootstrap confidence intervals for distribution parameters.
  Returns map of parameter name to {:point-estimate :ci-lower :ci-upper}.
  Accepts both vectors and typed arrays."
  [dist samples {:keys [n-bootstrap alpha rng-factory]
                 :or {n-bootstrap 200
                      alpha 0.05
                      rng-factory random/make-well-rng-1024a}}]
  (let [typed? (arr/typed-array? samples)
        ^long n (if typed?
                  (arr/length samples)
                  (count samples))
        n-bootstrap (long n-bootstrap)
        alpha (double alpha)
        bootstrap-size (parameter-sample-size n)
        quantiles [(/ alpha 2.0) (- 1.0 (/ alpha 2.0))]
        ;; Bootstrap the MLE fitting
        fit-fn (fn [s] (fit-distribution dist s))
        ;; Resample function - creates a double-array for bootstrap sample
        resample-fn (if typed?
                      (fn [indices]
                        (let [^doubles boot-arr (double-array (count indices))]
                          (dotimes [i (count indices)]
                            (aset
                             boot-arr
                             i
                             (arr/get-double samples (int (nth indices i)))))
                          (arr/->double-array boot-arr)))
                      (fn [indices]
                        (mapv #(nth samples (int %)) indices)))
        ;; Run bootstrap
        bootstrap-fits
        (loop [i (long 0)
               results []]
          (if (>= i n-bootstrap)
            results
            (let [rng (rng-factory)
                  indices (sampling/sample-uniform bootstrap-size n rng)
                  boot-samples (resample-fn indices)
                  fit (fit-fn boot-samples)]
              (recur (inc i)
                     (if (:error fit)
                       results
                       (conj results (:params fit)))))))
        ;; Extract parameter estimates
        param-keys (case dist
                     :gamma [:shape :scale]
                     :lognormal [:mu :sigma]
                     :inverse-gaussian [:mu :lambda]
                     :weibull [:shape :scale])
        ;; Compute CIs for each parameter
        original-fit (fit-fn samples)]
    (when-not (:error original-fit)
      (into {}
            (for [param-key param-keys]
              (let [values (mapv #(get % param-key) bootstrap-fits)
                    sorted-vals (sort values)
                    n-boot (count sorted-vals)]
                (when (>= n-boot 10)
                  [param-key
                   {:point-estimate (get-in original-fit [:params param-key])
                    :ci-lower (nth
                               sorted-vals
                               (long (* n-boot (double (first quantiles)))))
                    :ci-upper (nth sorted-vals (min (dec n-boot)
                                                    (long
                                                     (*
                                                      n-boot
                                                      (double
                                                       (second
                                                        quantiles))))))}])))))))

(defn- fit-distributions-for-metric
  "Fit all applicable distributions to samples for a single metric.
  Returns fit results including best model selection.
  Accepts both vectors and typed arrays."
  [samples options]
  (let [{:keys [distributions]} options
        ;; Support both typed arrays and vectors
        ^long n (if (arr/typed-array? samples)
                  (arr/length samples)
                  (count samples))
        ;; Compute sample statistics for moment-match prefilter
        ;; core/mean and core/variance work with typed arrays directly
        mean-val (core/mean samples)
        var-val (core/variance samples)
        ;; Determine which distributions to fit
        requested-dists (if distributions
                          (set distributions)
                          all-distributions)
        ;; Use moment-match prefilter to screen distributions
        prefilter-results (moment-match/moment-match-prefilter
                           mean-val
                           var-val
                           requested-dists)
        suitable-dists (moment-match/suitable-distributions
                        mean-val
                        var-val
                        requested-dists)
        ;; Fit each distribution - MLE/GOF functions now accept typed arrays
        fit-results
        (into {}
              (for [dist requested-dists]
                (if (contains? suitable-dists dist)
                  (let [fit (fit-distribution dist samples)]
                    (if (:error fit)
                      [dist {:error (:error fit)}]
                      (let [{:keys [params log-likelihood]} fit
                            cdf-fn (make-cdf-fn dist params)
                            gof (compute-gof-tests samples cdf-fn)
                            ic (compute-information-criteria
                                dist
                                n
                                log-likelihood)]
                        [dist (merge {:params params
                                      :log-likelihood log-likelihood}
                                     ic
                                     gof)])))
                  ;; Distribution failed moment-match prefilter
                  [dist {:skipped :moment-match-failed
                         :prefilter-result (get prefilter-results dist)}])))
        ;; Find best model by AIC (lowest AIC wins)
        valid-fits (filter
                    (fn [[_ v]]
                      (and (:aic v) (not (:error v)) (not (:skipped v))))
                    fit-results)
        best-model (when (seq valid-fits)
                     (first (apply min-key (fn [[_ v]] (:aic v)) valid-fits)))
        best-aic (when best-model (get-in fit-results [best-model :aic]))
        ;; Add delta-AIC to each fit
        fit-results-with-delta
        (into {}
              (for [[dist result] fit-results]
                [dist (if (and (:aic result) best-aic)
                        (assoc result :delta-aic (- (double (:aic result))
                                                    (double best-aic)))
                        result)]))
        ;; Bootstrap parameter CIs for best model only
        parameter-cis (when best-model
                        {best-model (bootstrap-parameter-ci
                                     best-model samples
                                     options)})]
    {:n n
     :warning (when (< n 30) :small-sample)
     :distributions fit-results-with-delta
     :best-model best-model
     :parameter-cis parameter-cis}))

(defn distribution-fit-for-metric
  "Compute distribution fitting for a single metric's samples.

  Returns fit results including :sample-range [min max] of the filtered samples
  used for fitting, enabling viewers to display consistent axis ranges."
  [metric->values outliers metric-config options]
  (try
    (let [p (:path metric-config)
          samples-arr (metric->values p)
          outliers-data (get-in outliers p)
          samples-arr (if-let [ols (:outliers outliers-data)]
                        (remove-outliers samples-arr ols)
                        samples-arr)
          n (arr/length samples-arr)]
      (when (> n 2)
        ;; Use stats functions that accept typed arrays for min/max
        (let [sample-min (core/min samples-arr)
              sample-max (core/max samples-arr)]
          (assoc (fit-distributions-for-metric samples-arr options)
                 :sample-range [sample-min sample-max]))))
    (catch Exception e
      {:error (.getMessage e)})))

(defmethod methods/distribution-fit :criterium/metrics-samples
  [metrics-samples outliers metric-configs options]
  (let [metric->values (util/metric->values metrics-samples)
        outliers (when outliers (util/outliers outliers))
        fit-results
        (->> metric-configs
             (mapv
              (fn [metric-config]
                (let [p (:path metric-config)]
                  [p (distribution-fit-for-metric
                      metric->values outliers metric-config options)])))
             (filterv (comp some? second))
             (into {}))]
    (when (seq fit-results)
      {:type :criterium/distribution-fit
       :fits fit-results
       :transform collect-plan/identity-transforms})))

;;; Tail Analysis

(defn- find-stable-hill-estimate
  "Find a stable region in the Hill plot and return the estimate.
  Uses a simple heuristic: look for a plateau where estimates don't vary much.
  Returns the median estimate from the most stable region."
  [hill-results]
  (when (seq hill-results)
    (let [estimates (mapv :estimate hill-results)
          n (count estimates)]
      (if (< n 5)
        ;; Not enough points, return median
        (nth (sort estimates) (quot n 2))
        ;; Look for stable region using rolling variance
        (let [window-size (max 5 (quot n 10))
              ;; Compute rolling variance
              rolling-vars
              (for [i (range (- n window-size))]
                (let [i (long i)
                      window (subvec estimates i (+ i window-size))
                      mean (/ (double (reduce + window)) window-size)
                      var (/
                           (double
                            (reduce
                             +
                             (map #(Math/pow (- (double %) mean) 2) window)))
                           window-size)]
                  {:start i :variance var :mean mean}))
              ;; Find region with minimum variance
              best-region (apply min-key :variance rolling-vars)]
          (:mean best-region))))))

(defn- compute-high-quantiles-gpd
  "Compute high quantiles using GPD extrapolation.
  For probability p above the threshold:
    Q(p) = u + Q_GPD((p - F(u)) / (1 - F(u)))
  where F(u) is the proportion of data below threshold."
  [sorted-samples ^double threshold gpd-fit quantiles]
  (let [n (arr/length sorted-samples)
        ;; Proportion below threshold
        n-below (loop [i 0]
                  (if (or (>= i n)
                          (> (arr/get-double sorted-samples i) threshold))
                    i
                    (recur (inc i))))
        f-u (/ (double n-below) n)
        {:keys [xi sigma]} gpd-fit
        gpd-quantile-fn (tail/gpd-quantile xi sigma)]
    (into {}
          (for [p quantiles]
            (let [p (double p)]
              (if (<= p f-u)
                ;; Below threshold, use empirical quantile
                (let [idx (min (dec n) (long (* p (dec n))))]
                  [p (arr/get-double sorted-samples idx)])
                ;; Above threshold, use GPD extrapolation
                (let [;; Transform p to GPD scale
                      p-excess (/ (- p f-u) (- 1.0 f-u))
                      gpd-q (double (gpd-quantile-fn p-excess))]
                  [p (+ threshold gpd-q)])))))))

(defn tail-analysis-for-metric
  "Compute tail analysis for a single metric's samples.

  Uses raw samples WITHOUT outlier filtering - tail analysis requires the
  extreme values that would normally be considered outliers.

  Options:
    :threshold - explicit threshold value for POT
    :threshold-quantile - quantile to use as threshold (default 0.9)
    :k-range - range of k values for Hill estimator
    :high-quantiles - quantiles to estimate (default [0.99 0.999 0.9999])"
  [metric->values metric-config options]
  (try
    (let [p (:path metric-config)
          ;; Use raw samples - no outlier filtering for tail analysis
          samples-arr (metric->values p)
          n (arr/length samples-arr)]
      (when (> n 30) ; Need sufficient samples for tail analysis
        (let [sorted-samples (arr/sorted samples-arr)
              ;; Determine threshold
              threshold-quantile (or (:threshold-quantile options) 0.9)
              threshold (or (:threshold options)
                            (core/quantile threshold-quantile sorted-samples))
              threshold (double threshold)
              ;; Compute percentiles for tail ratios
              p95 (core/quantile 0.95 sorted-samples)
              p99 (core/quantile 0.99 sorted-samples)
              p999 (core/quantile 0.999 sorted-samples)
              tail-ratios (tail/tail-ratios {:p95 p95 :p99 p99 :p999 p999})
              ;; Hill estimator
              k-range (or (:k-range options)
                          (tail/hill-estimator-default-k-range n))
              hill-results (when (seq k-range)
                             (tail/hill-estimator sorted-samples k-range))
              stable-estimate (find-stable-hill-estimate hill-results)
              ;; GPD fitting on exceedances
              exceedances (tail/exceedances-over-threshold
                           sorted-samples
                           threshold)
              n-exceed (arr/length exceedances)
              gpd-fit (when (> n-exceed 10)
                        (try
                          (tail/gpd-mle exceedances)
                          (catch Exception _e nil)))
              ;; Mean residual life
              mrl-thresholds (tail/mean-residual-life-default-thresholds
                              sorted-samples)
              mrl-results (when (seq mrl-thresholds)
                            (tail/mean-residual-life
                             sorted-samples
                             mrl-thresholds))
              ;; High quantile estimation using GPD
              high-quantile-probs (or
                                   (:high-quantiles options)
                                   [0.99 0.999 0.9999])
              high-quantiles (when gpd-fit
                               (compute-high-quantiles-gpd
                                sorted-samples
                                threshold
                                gpd-fit
                                high-quantile-probs))]
          {:n n
           :threshold threshold
           :threshold-quantile threshold-quantile
           :tail-ratios tail-ratios
           :hill (when (seq hill-results)
                   {:k-range (mapv :k hill-results)
                    :estimates (mapv :estimate hill-results)
                    :tail-indices (mapv :tail-index hill-results)
                    :stable-estimate stable-estimate})
           :gpd (when gpd-fit
                  {:threshold threshold
                   :xi (:xi gpd-fit)
                   :sigma (:sigma gpd-fit)
                   :log-likelihood (:log-likelihood gpd-fit)
                   :exceedances-count n-exceed})
           :mrl (when (seq mrl-results)
                  {:thresholds (mapv :threshold mrl-results)
                   :values (mapv :mrl mrl-results)
                   :n-exceed (mapv :n-exceed mrl-results)})
           :high-quantiles high-quantiles
           :empirical-quantiles {:p95 p95 :p99 p99 :p999 p999}})))
    (catch Exception e
      {:error (.getMessage e)})))

(defmethod methods/tail-analysis :criterium/metrics-samples
  [metrics-samples metric-configs options]
  (let [metric->values (util/metric->values metrics-samples)
        ;; Note: no outlier filtering - we use raw samples for tail analysis
        tail-results
        (->> metric-configs
             (mapv
              (fn [metric-config]
                (let [p (:path metric-config)]
                  [p
                   (tail-analysis-for-metric
                    metric->values
                    metric-config
                    options)])))
             (filterv (comp some? second))
             (into {}))]
    (when (seq tail-results)
      {:type :criterium/tail-analysis
       :tail-analysis tail-results
       :transform collect-plan/identity-transforms})))

;;; Autocorrelation Analysis

(defn autocorrelation-for-metric
  "Compute autocorrelation analysis for a single metric's samples.

  When outliers is provided, filters outlier samples before computing ACF.
  When outliers is nil, uses all samples (for pattern detection before
  outlier removal).

  Returns nil for metrics with insufficient samples (n < 20)."
  [metric->values outliers metric-config _options]
  (let [p (:path metric-config)
        samples-arr (metric->values p)
        outliers-data (get-in outliers p)
        samples-arr (if-let [ols (:outliers outliers-data)]
                      (remove-outliers samples-arr ols)
                      samples-arr)]
    (when samples-arr
      (let [n (arr/length samples-arr)
            ;; Convert typed array to primitive double array
            ^doubles samples-doubles (double-array n)]
        (dotimes [i n]
          (aset samples-doubles i (arr/get-double samples-arr i)))
        (autocorrelation/analyse-autocorrelation samples-doubles)))))

(defmethod methods/autocorrelation :criterium/metrics-samples
  [metrics-samples outliers metric-configs _options]
  (let [metric->values (util/metric->values metrics-samples)
        outliers (when outliers (util/outliers outliers))
        autocorr-results
        (->> metric-configs
             (mapv
              (fn [metric-config]
                (let [p (:path metric-config)]
                  [p (autocorrelation-for-metric
                      metric->values outliers metric-config {})])))
             (filterv (comp some? second))
             (into {}))]
    (when (seq autocorr-results)
      {:type :criterium/autocorrelation
       :autocorrelation autocorr-results
       :transform collect-plan/identity-transforms})))
