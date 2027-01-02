(ns criterium.validation.kde-stats-validation-test
  "Validation tests for KDE-based statistics integration against R reference.

  R integrates the sum of normal densities that the samples and the bandwidth
  define. It does not use the grid or the density of criterium.

  Tests skip gracefully when R/Rserve is unavailable."
  (:require
   [clojure.test :refer [deftest is testing]]
   [criterium.analyse.metrics-samples :as metrics-samples]
   [criterium.array :as arr]
   [criterium.r-validation.r :as r :refer [vec->r-str]]
   [criterium.stats.kde :as kde]
   [criterium.test.assert :refer [approx=]]))

;;; Test data sets
;; Reuse datasets from kde_validation_test for consistency

(def simple-doubles [1.5 2.3 3.7 4.1 5.9 6.2 7.8 8.4 9.1 10.0])

(def normal-like
  [2.1 3.5 4.2 4.8 5.1 5.3 5.5 5.7 5.9 6.0
   6.1 6.2 6.3 6.5 6.7 6.9 7.1 7.5 8.2 9.8])

(def bimodal-data
  [1.0 1.2 1.5 1.8 2.0 2.1 2.3
   8.0 8.2 8.5 8.7 9.0 9.1 9.3])

(def skewed-data
  [1.0 1.1 1.2 1.3 1.5 1.8 2.0 2.5 3.0 4.0 6.0 10.0])

;;; Helper functions

(defn- r-kde-stats
  "Compute the mean and variance of a Gaussian KDE in R, by integration.
  Returns [mean variance]."
  [data bandwidth]
  (r/r-eval
   (str "x <- " (vec->r-str data) ";"
        "h <- " bandwidth ";"
        "f <- function(t) sapply(t, function(u) mean(dnorm(u, x, h)));"
        "int <- function(g) integrate(g, min(x) - 10 * h, max(x) + 10 * h,"
        " rel.tol=1e-10, subdivisions=2000)$value;"
        "m <- int(function(t) t * f(t));"
        "v <- int(function(t) (t - m)^2 * f(t));"
        "c(m, v)")))

(defn- clj-kde-stats
  "Compute KDE-based statistics using criterium's implementation.
  Returns map with :mean, :variance, :bandwidth."
  [data n-points]
  (let [kde-result (kde/kde (arr/->double-array (double-array data))
                            {:n-points n-points})
        stats (#'metrics-samples/kde-stats-for-metric kde-result)]
    {:mean (:mean stats)
     :variance (:variance stats)
     :bandwidth (:bandwidth kde-result)}))

;;; Tests

(deftest kde-stats-mean-validation-test
  ;; Validates the recorded mean against ∫ x·f(x) dx of the full density in R.
  (testing "kde-stats mean"
    (if-not (r/r-available?)
      (do
        (println "Skipping kde-stats mean validation: R/Rserve not available")
        (is true "Skipped - R unavailable"))
      (let [n-points 512]
        (testing "with simple doubles"
          (let [clj-stats (clj-kde-stats simple-doubles n-points)
                [r-mean _] (r-kde-stats simple-doubles (:bandwidth clj-stats))]
            (is (approx= r-mean (:mean clj-stats) 1e-6)
                (format "mean mismatch: R=%.10f, clj=%.10f" r-mean (:mean clj-stats)))))

        (testing "with normal-like distribution"
          (let [clj-stats (clj-kde-stats normal-like n-points)
                [r-mean _] (r-kde-stats normal-like (:bandwidth clj-stats))]
            (is (approx= r-mean (:mean clj-stats) 1e-6)
                (format "mean mismatch: R=%.10f, clj=%.10f" r-mean (:mean clj-stats)))))

        (testing "with bimodal data"
          (let [clj-stats (clj-kde-stats bimodal-data n-points)
                [r-mean _] (r-kde-stats bimodal-data (:bandwidth clj-stats))]
            (is (approx= r-mean (:mean clj-stats) 1e-6)
                (format "mean mismatch: R=%.10f, clj=%.10f" r-mean (:mean clj-stats)))))

        (testing "with skewed data"
          (let [clj-stats (clj-kde-stats skewed-data n-points)
                [r-mean _] (r-kde-stats skewed-data (:bandwidth clj-stats))]
            (is (approx= r-mean (:mean clj-stats) 1e-6)
                (format "mean mismatch: R=%.10f, clj=%.10f" r-mean (:mean clj-stats)))))))))

(deftest kde-stats-variance-validation-test
  ;; Validates the recorded variance against ∫ (x-μ)²·f(x) dx of the full
  ;; density in R.
  (testing "kde-stats variance"
    (if-not (r/r-available?)
      (do
        (println "Skipping kde-stats variance validation: R/Rserve not available")
        (is true "Skipped - R unavailable"))
      (let [n-points 512]
        (testing "with simple doubles"
          (let [clj-stats (clj-kde-stats simple-doubles n-points)
                [_ r-var] (r-kde-stats simple-doubles (:bandwidth clj-stats))]
            (is (approx= r-var (:variance clj-stats) 1e-6)
                (format "variance mismatch: R=%.10f, clj=%.10f" r-var (:variance clj-stats)))))

        (testing "with normal-like distribution"
          (let [clj-stats (clj-kde-stats normal-like n-points)
                [_ r-var] (r-kde-stats normal-like (:bandwidth clj-stats))]
            (is (approx= r-var (:variance clj-stats) 1e-6)
                (format "variance mismatch: R=%.10f, clj=%.10f" r-var (:variance clj-stats)))))

        (testing "with bimodal data"
          (let [clj-stats (clj-kde-stats bimodal-data n-points)
                [_ r-var] (r-kde-stats bimodal-data (:bandwidth clj-stats))]
            (is (approx= r-var (:variance clj-stats) 1e-6)
                (format "variance mismatch: R=%.10f, clj=%.10f" r-var (:variance clj-stats)))))

        (testing "with skewed data"
          (let [clj-stats (clj-kde-stats skewed-data n-points)
                [_ r-var] (r-kde-stats skewed-data (:bandwidth clj-stats))]
            (is (approx= r-var (:variance clj-stats) 1e-6)
                (format "variance mismatch: R=%.10f, clj=%.10f" r-var (:variance clj-stats)))))))))

(deftest kde-stats-consistency-test
  ;; Validates that KDE-based statistics are consistent with sample statistics
  ;; for distributions where they should converge (unimodal, symmetric).
  ;; This test doesn't require R.
  (testing "kde-stats consistency with sample statistics"
    (let [n-points 512]
      (testing "mean converges to sample mean for normal-like data"
        (let [sample-mean (/ (double (reduce + normal-like)) (count normal-like))
              clj-stats (clj-kde-stats normal-like n-points)]
          ;; KDE mean should be within 5% of sample mean for unimodal data
          (is (approx= sample-mean (:mean clj-stats) 0.05)
              (format "KDE mean should approximate sample mean: sample=%.10f, kde=%.10f"
                      sample-mean (:mean clj-stats)))))

      (testing "variance converges to sample variance for normal-like data"
        (let [sample-mean (/ (double (reduce + normal-like)) (count normal-like))
              sample-var (/ (double (reduce + (map #(Math/pow (- ^double % sample-mean) 2) normal-like)))
                            (dec (count normal-like)))
              clj-stats (clj-kde-stats normal-like n-points)]
          ;; KDE variance should be within 20% of sample variance
          ;; (KDE smoothing tends to increase apparent variance slightly)
          (is (approx= sample-var (:variance clj-stats) 0.20)
              (format "KDE variance should approximate sample variance: sample=%.10f, kde=%.10f"
                      sample-var (:variance clj-stats))))))))
