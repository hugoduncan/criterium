(ns criterium.stats.kde-test
  ;; Tests for the KDE (Kernel Density Estimation) module.
  ;; Verifies ISJ bandwidth selection, Gaussian KDE evaluation,
  ;; mode detection, and bootstrap confidence intervals.
  (:require
   [clojure.test :refer [deftest is testing]]
   [criterium.array :as arr]
   [criterium.random.interface :as random]
   [criterium.stats.kde :as kde]
   [criterium.test-utils :as tu :refer [approx=]]))

(defn- darr
  "Create a DoubleArray from a sequence."
  [coll]
  (arr/->double-array (double-array coll)))

(defn rand-double
  "Returns a random double between 0 and 1."
  ^double []
  (clojure.core/rand))

(deftest silverman-bandwidth-test
  ;; Tests Silverman's rule of thumb bandwidth selector against
  ;; expected values for known distributions.
  (testing "silverman-bandwidth"
    (testing "returns reasonable bandwidth for uniform data"
      (let [data (darr (range 0 100))
            h (kde/silverman-bandwidth data)]
        (is (pos? h) "bandwidth should be positive")
        (is (< h 50) "bandwidth should be less than half the range")))

    (testing "returns smaller bandwidth for tighter distributions"
      (let [wide-data (darr (range 0 100))
            narrow-data (darr (range 45 55))
            h-wide (kde/silverman-bandwidth wide-data)
            h-narrow (kde/silverman-bandwidth narrow-data)]
        (is (< h-narrow h-wide)
            "narrow distribution should have smaller bandwidth")))))

(deftest isj-bandwidth-test
  ;; Tests the ISJ bandwidth selector, which should produce reasonable
  ;; bandwidths and fall back to Silverman when ISJ gives unreasonable results.
  (testing "isj-bandwidth"
    (testing "returns positive bandwidth"
      (let [data (darr (range 0 100))
            h (kde/isj-bandwidth data)]
        (is (pos? h) "bandwidth should be positive")))

    (testing "falls back to Silverman for problematic data"
      ;; Bimodal data where ISJ might give too large a bandwidth
      (let [bimodal (darr (concat (range 0 10) (range 90 100)))
            h (kde/isj-bandwidth bimodal)]
        (is
         (< h 45)
         "should not return bandwidth larger than half the range")))))

(deftest gaussian-kde-test
  ;; Tests the Gaussian KDE evaluation function for correct density
  ;; estimation properties.
  (testing "gaussian-kde"
    (testing "density integrates to approximately 1"
      (let [data    (darr [1.0 2.0 3.0 4.0 5.0])
            h       1.0
            grid    (double-array (range 0.0 6.0 0.1))
            density (kde/gaussian-kde data h grid)
            dx      0.1
            total   (* dx (double (reduce + density)))]
        (is (< (Math/abs (- total 1.0)) 0.1)
            "density should integrate to approximately 1")))

    (testing "density is highest near data concentration"
      (let [data             (darr (repeat 10 5.0))
            h                1.0
            grid             (double-array [0.0 2.5 5.0 7.5 10.0])
            ^doubles density (kde/gaussian-kde data h grid)]
        (is (> (aget density 2) (aget density 0))
            "density at mode should be higher than at edges")
        (is (> (aget density 2) (aget density 4))
            "density at mode should be higher than at edges")))))

(deftest find-modes-test
  ;; Tests mode detection for unimodal and multimodal distributions.
  (testing "find-modes"
    (testing "finds single mode in unimodal density"
      (let [grid (double-array [0 1 2 3 4 5 6])
            ;; Peak at position 3
            density (double-array [0.1 0.2 0.3 0.5 0.3 0.2 0.1])
            modes (kde/find-modes grid density)]
        (is (= 1 (count modes)) "should find exactly one mode")
        (is (= 3.0 (:location (first modes))) "mode should be at position 3")))

    (testing "finds multiple modes in bimodal density"
      (let [grid (double-array [0 1 2 3 4 5 6 7 8])
            ;; Peaks at positions 2 and 6
            density (double-array [0.1 0.2 0.4 0.2 0.1 0.2 0.4 0.2 0.1])
            modes (kde/find-modes grid density)]
        (is (= 2 (count modes)) "should find two modes")
        (is (= #{2.0 6.0} (set (map :location modes)))
            "modes should be at positions 2 and 6")))

    (testing "returns modes sorted by density"
      (let [grid (double-array [0 1 2 3 4 5 6 7 8])
            ;; Higher peak at 2, lower peak at 6
            density (double-array [0.1 0.2 0.5 0.2 0.1 0.2 0.3 0.2 0.1])
            modes (kde/find-modes grid density)]
        (is (= 2.0 (:location (first modes)))
            "first mode should be the highest peak")))))

(deftest kde-confidence-bands-test
  ;; Tests bootstrap confidence bands for KDE density estimates.
  (testing "kde-confidence-bands"
    (testing "returns lower and upper bands of correct size"
      (let [data (darr (range 0 50))
            h 2.0
            grid (double-array (range 0.0 50.0 1.0))
            bands (kde/kde-confidence-bands data h grid {:n-bootstrap 20})
            n-grid (alength grid)]
        (is (= n-grid (alength ^doubles (:lower bands))))
        (is (= n-grid (alength ^doubles (:upper bands))))))

    (testing "lower band <= upper band at all points"
      (let [data (darr (range 0 50))
            h 2.0
            grid (double-array (range 0.0 50.0 2.0))
            bands (kde/kde-confidence-bands data h grid {:n-bootstrap 20})
            lower ^doubles (:lower bands)
            upper ^doubles (:upper bands)
            n (alength lower)]
        (is (every? true?
                    (for [i (range n)]
                      (<= (aget lower i) (aget upper i))))
            "lower band should be <= upper band everywhere")))))

(deftest kde-test
  ;; Tests the main kde function for correct output structure
  ;; and reasonable values. Note: modes are now computed separately
  ;; via the modes analysis step.
  (testing "kde"
    (testing "returns correct structure"
      (let [data (darr (range 0 100))
            result (kde/kde data {:n-bootstrap 10 :n-points 32})]
        (is (= :criterium/kde (:type result)))
        (is (number? (:bandwidth result)))
        (is (vector? (:grid result)))
        (is (vector? (:density result)))
        (is (vector? (:lower-band result)))
        (is (vector? (:upper-band result)))
        (is (nil? (:modes result)) "modes are computed separately")
        (is (= 100 (:n result)))))

    (testing "gives the mean and variance of the full density"
      ;; The grid of the result cuts the tails. The integral uses a grid that
      ;; has the full density.
      (doseq [[label values] {"one mode"  [4.8 5.1 5.3 5.5 5.9 6.1 6.5 7.0]
                              "two modes" [1.0 1.2 1.5 1.8 8.0 8.2 8.5 9.3]}]
        (testing label
          (let [data     (darr values)
                {:keys [bandwidth mean variance]}
                (kde/kde data {:n-bootstrap 2})
                h        (double bandwidth)
                low      (- (double (reduce min values)) (* 10.0 h))
                high     (+ (double (reduce max values)) (* 10.0 h))
                n        4096
                dx       (/ (- high low) (dec n))
                grid     (double-array n)
                _        (dotimes [i n] (aset grid i (+ low (* dx i))))
                density  (kde/gaussian-kde-direct data h grid)
                ;; The density is zero at both ends, thus the sum is equal to
                ;; the trapezoidal rule.
                integral (fn [f]
                           (* dx (double
                                  (reduce + (map (fn [^double x ^double y]
                                                   (* (double (f x)) y))
                                                 grid
                                                 density)))))
                centre   (double (integral identity))]
            (is (approx= 1.0 (integral (constantly 1.0)) 1e-9))
            (is (approx= centre mean 1e-9))
            (is (approx= (integral (fn [^double x]
                                     (let [d (- x centre)] (* d d))))
                         variance
                         1e-9))))))

    (testing "gives the same result for a LongArray and the equal DoubleArray"
      (let [values [3 1 4 1 5 9 2 6 5 3 5 8 9 7 9]
            result (fn [data]
                     ;; The same seeds for each call, and a different seed for
                     ;; each bootstrap sample.
                     (let [seed (atom 0)]
                       (kde/kde data
                                {:n-bootstrap 20
                                 :rng-factory #(random/make-well-rng-1024a
                                                (swap! seed inc))})))]
        (is (= (result (darr values))
               (result (arr/->long-array (long-array values)))))))

    (testing "throws on empty data"
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"empty"
                            (kde/kde (darr [])))))

    (testing "throws on constant data"
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"same"
                            (kde/kde (darr (repeat 10 5.0))))))

    (testing "respects custom bandwidth"
      (let [data (darr (range 0 100))
            h 5.0
            result (kde/kde data {:bandwidth h :n-bootstrap 10})]
        (is (= h (:bandwidth result)))))))

(deftest dct-ii-test
  ;; Tests DCT-II implementation for basic properties.
  (testing "dct-ii"
    (testing "first coefficient equals sum of inputs"
      (let [data (double-array [1.0 2.0 3.0 4.0])
            ^doubles result (kde/dct-ii data)]
        (is (< (Math/abs (- (aget result 0) 10.0)) 0.001)
            "DC component should equal sum of inputs")))

    (testing "returns array of same size"
      (let [data (double-array [1.0 2.0 3.0 4.0 5.0 6.0 7.0 8.0])
            ^doubles result (kde/dct-ii data)]
        (is (= 8 (alength result)))))))

(deftest dct-via-fft-test
  ;; Tests FFT-based DCT-II matches direct implementation.
  ;; Verifies numerical accuracy and performance improvement.
  (testing "dct-via-fft"
    (testing "matches dct-ii-direct for small inputs"
      (let [data (double-array [1.0 2.0 3.0 4.0])
            ^doubles fft-result (kde/dct-via-fft data)
            ^doubles direct-result (kde/dct-ii-direct data)
            tolerance 1e-10]
        (is (= (alength fft-result) (alength direct-result)))
        (doseq [i (range (alength fft-result))]
          (is (< (Math/abs (- (aget fft-result i) (aget direct-result i)))
                 tolerance)
              (format "Mismatch at index %d: FFT=%.12f Direct=%.12f"
                      i (aget fft-result i) (aget direct-result i))))))

    (testing "matches dct-ii-direct for power-of-2 sizes"
      (doseq [n [8 16 32 64 128]]
        (let [data (double-array (map #(Math/sin (* 0.1 (double %))) (range n)))
              ^doubles fft-result (kde/dct-via-fft data)
              ^doubles direct-result (kde/dct-ii-direct data)
              tolerance 1e-10]
          (doseq [i (range n)]
            (is (< (Math/abs (- (aget fft-result i) (aget direct-result i)))
                   tolerance)
                (format "n=%d, i=%d: FFT=%.12f Direct=%.12f"
                        n i (aget fft-result i) (aget direct-result i)))))))

    (testing "matches dct-ii-direct for ISJ grid size (1024)"
      (let [n 1024
            data (double-array (map #(Math/sin (* 0.01 (double %))) (range n)))
            ^doubles fft-result (kde/dct-via-fft data)
            ^doubles direct-result (kde/dct-ii-direct data)
            tolerance 1e-9]
        (doseq [i (range n)]
          (is (< (Math/abs (- (aget fft-result i) (aget direct-result i)))
                 tolerance)
              (format "i=%d: FFT=%.12f Direct=%.12f"
                      i (aget fft-result i) (aget direct-result i))))))))

(deftest ^:slow dct-via-fft-performance-test
  ;; Verifies DCT-II via FFT completes in reasonable time for ISJ grid size.
  (testing "dct-via-fft performance"
    (testing "completes m=1024 in under 10ms"
      (let [n 1024
            data (double-array (map #(Math/sin (* 0.01 (double %))) (range n)))
            ;; Warm up JIT
            _ (dotimes [_ 100] (kde/dct-via-fft data))
            ;; Time 100 iterations
            start (System/nanoTime)
            _ (dotimes [_ 100] (kde/dct-via-fft data))
            elapsed-ms (/ (- (System/nanoTime) start) 1e6)
            per-call-ms (/ elapsed-ms 100.0)]
        (is (< per-call-ms 10.0)
            (format "DCT via FFT took %.3f ms per call" per-call-ms))))))

(deftest linear-bin-test
  ;; Tests linear binning for correct distribution of weights.
  (testing "linear-bin"
    (testing "weights sum to 1"
      (let [data          (darr [1.0 2.0 3.0 4.0 5.0])
            grid          (double-array [0.0 2.0 4.0 6.0])
            ^doubles weights (kde/linear-bin data grid)
            ^double total (reduce + weights)]
        (is (< (Math/abs (- total 1.0)) 0.0001)
            "weights should sum to 1")))

    (testing "data at grid point goes to that bin"
      (let [data    (darr [2.0])
            grid    (double-array [0.0 2.0 4.0 6.0])
            ^doubles weights (kde/linear-bin data grid)]
        (is (> (aget weights 1) 0.9)
            "weight should be concentrated at matching grid point")))))

(deftest count-modes-test
  ;; Tests the count-modes function for mode counting at different bandwidths.
  (testing "count-modes"
    (testing "finds single mode for unimodal data with appropriate bandwidth"
      (let [data (darr (range 0 100))]
        (is (= 1 (kde/count-modes data 20.0 128))
            "large bandwidth should give single mode")))

    (testing "finds multiple modes for bimodal data with small bandwidth"
      (let [bimodal (darr (concat (repeat 50 10.0) (repeat 50 90.0)))]
        (is (>= (kde/count-modes bimodal 5.0 128) 2)
            "small bandwidth on bimodal data should find multiple modes")))))

(deftest critical-bandwidth-test
  ;; Tests critical bandwidth computation for mode testing.
  (testing "critical-bandwidth"
    (testing "returns positive bandwidth"
      (let [data (darr (range 0 100))
            h (kde/critical-bandwidth data 1 {})]
        (is (pos? h) "critical bandwidth should be positive")))

    (testing "larger k allows smaller bandwidth"
      (let [data (darr (range 0 100))
            h1 (kde/critical-bandwidth data 1 {})
            h2 (kde/critical-bandwidth data 2 {})]
        (is (<= h2 h1) "more modes allowed means smaller bandwidth OK")))

    (testing "finds appropriate bandwidth for bimodal data"
      (let [bimodal (darr (concat (repeat 50 10.0) (repeat 50 90.0)))
            h1 (kde/critical-bandwidth bimodal 1 {})
            h2 (kde/critical-bandwidth bimodal 2 {})]
        (is (> h1 h2) "bandwidth for 1 mode should be larger than for 2")))))

(deftest critical-bandwidths-test
  ;; Tests the critical-bandwidths function that computes bandwidths for
  ;; k=1 to max-k efficiently by using h_{k-1} as upper bound for h_k.
  (testing "critical-bandwidths"
    (testing "returns map with correct keys"
      (let [data (darr (range 0 100))
            result (kde/critical-bandwidths data (long 3) {})]
        (is (map? result))
        (is (= #{1 2 3} (set (keys result))))
        (doseq [k [1 2 3]]
          (is (pos? (get result k)) (str "h_" k " should be positive")))))

    (testing "bandwidths produce valid mode counts"
      ;; The key property: h_k should give <= k modes
      ;; Use moderately bimodal data (not extremely separated)
      (let [data (darr (concat (tu/gaussian-samples 50 30.0 10.0 1)
                               (tu/gaussian-samples 50 70.0 10.0 2)))
            result (kde/critical-bandwidths data (long 3) {:n-points 128})]
        (doseq [k [2 3]]  ; Start at k=2 since bimodal data may not fit k=1
          (let [h-k (double (get result k))
                n-modes (kde/count-modes data h-k (long 128))]
            (is (<= n-modes k)
                (str
                 "h_"
                 k
                 " = "
                 h-k
                 " should give <= "
                 k
                 " modes, got "
                 n-modes))))))

    (testing "bandwidths are monotonically decreasing"
      (let [data (darr
                  (concat (repeat 30 10.0) (repeat 30 50.0) (repeat 30 90.0)))
            result (kde/critical-bandwidths data (long 3) {})]
        (is (> (get result 1) (get result 2)) "h_1 > h_2")
        (is (>= (get result 2) (get result 3)) "h_2 >= h_3")))))

(deftest critical-bandwidth-h-max-test
  ;; Tests that providing h-max narrows the binary search correctly.
  (testing "critical-bandwidth with h-max"
    (testing "result with h-max is valid and bounded"
      ;; Use bimodal data where h_1 > h_2
      (let [data (darr (concat (repeat 50 10.0) (repeat 50 90.0)))
            h1 (kde/critical-bandwidth data (long 1) {:n-points 128})
            h2-with-bound (kde/critical-bandwidth
                           data
                           (long 2)
                           {:h-max h1 :n-points 128})]
        ;; h_2 should not exceed h_1
        (is (<= h2-with-bound h1)
            "h_2 with bound should not exceed h_1")
        ;; h_2 should produce <= 2 modes
        (is (<= (kde/count-modes data h2-with-bound (long 128)) 2)
            "h_2 should give <= 2 modes")))

    (testing "handles h-max smaller than needed (uses h-max as ceiling)"
      ;; This tests edge case where h-max is set too low
      (let [data (darr (range 0 100))
            h1 (kde/critical-bandwidth data (long 1) {})
            ;; Provide a very small h-max that won't work for k=1
            h1-with-small-max
            (kde/critical-bandwidth data (long 1) {:h-max (/ h1 10.0)})]
        ;; Result should be clamped to h-max or nearby
        (is (<= h1-with-small-max (/ h1 10.0))
            "result should not exceed h-max")))))

(deftest cached-critical-bandwidth-silverman-test
  ;; Tests that silverman-test produces identical results with cached bandwidth.
  (testing "silverman-test with cached-critical-bandwidth"
    (testing "produces identical results to uncached version"
      (let [data (darr (range 0 100))
            h-crit (kde/critical-bandwidth data (long 1) {:n-points 128})
            ;; Use fixed seed for reproducibility
            opts {:n-bootstrap 50 :n-points 128}
            ;; Both should produce same critical bandwidth
            result-computed (kde/silverman-test data (long 1) opts)
            result-cached (kde/silverman-test data (long 1)
                                              (assoc
                                               opts
                                               :cached-critical-bandwidth
                                               h-crit))]
        (is (= h-crit (:critical-bandwidth result-cached))
            "cached bandwidth should be used")
        (is (< (Math/abs (- (double (:critical-bandwidth result-computed))
                            (double (:critical-bandwidth result-cached))))
               1e-10)
            "bandwidths should match")))))

(deftest cached-critical-bandwidth-acr-test
  ;; Tests that acr-test produces identical results with cached bandwidth.
  (testing "acr-test with cached-critical-bandwidth"
    (testing "produces identical results to uncached version"
      (let [data (darr (range 0 100))
            h-crit (kde/critical-bandwidth data (long 1) {:n-points 128})
            opts {:n-bootstrap 50 :n-points 128}
            result-computed (kde/acr-test data (long 1) opts)
            result-cached (kde/acr-test data (long 1)
                                        (assoc
                                         opts
                                         :cached-critical-bandwidth
                                         h-crit))]
        (is (= h-crit (:critical-bandwidth result-cached))
            "cached bandwidth should be used")
        (is (< (Math/abs (- (double (:critical-bandwidth result-computed))
                            (double (:critical-bandwidth result-cached))))
               1e-10)
            "bandwidths should match")))))

(deftest cached-critical-bandwidth-locate-modes-test
  ;; Tests that locate-modes produces identical results with cached bandwidth.
  (testing "locate-modes with cached-critical-bandwidth"
    (testing "produces identical results to uncached version"
      (let [data (darr (concat (tu/gaussian-samples 50 10.0 2.0 1)
                               (tu/gaussian-samples 50 50.0 2.0 2)))
            h-crit (kde/critical-bandwidth data (long 2) {:n-points 128})
            result-computed (kde/locate-modes data (long 2) {:n-points 128})
            result-cached (kde/locate-modes data (long 2)
                                            {:n-points 128
                                             :cached-critical-bandwidth h-crit})]
        (is (= h-crit (:critical-bandwidth result-cached))
            "cached bandwidth should be used")
        (is (= (count (:modes result-computed)) (count (:modes result-cached)))
            "mode count should match")
        (is (= (count (:antimodes result-computed)) (count (:antimodes result-cached)))
            "antimode count should match")))))

(deftest silverman-test-test
  ;; Tests Silverman's bootstrap test for multimodality.
  (testing "silverman-test"
    (testing "returns correct structure"
      (let [data (darr (range 0 100))
            result (kde/silverman-test data 1 {:n-bootstrap 20})]
        (is (= 1 (:k result)))
        (is (number? (:critical-bandwidth result)))
        (is (number? (:p-value result)))
        (is (<= 0 (:p-value result) 1) "p-value should be between 0 and 1")
        (is (boolean? (:corrected? result)))))

    (testing "applies Hall-York correction for k=1"
      (let [data (darr (range 0 100))
            result (kde/silverman-test data 1 {:n-bootstrap 20})]
        (is (:corrected? result) "k=1 should have correction applied")))

    (testing "does not apply correction for k>1"
      (let [data (darr (range 0 100))
            result (kde/silverman-test data 2 {:n-bootstrap 20})]
        (is (not (:corrected? result)) "k>1 should not have correction")))

    (testing "unimodal Gaussian data should not reject k=1"
      ;; Generate proper Gaussian data using Box-Muller transform
      (let [n 200
            normals (loop [i 0 result []]
                      (if (>= i n)
                        result
                        (let [u1 (max 1e-10 (rand-double))
                              u2 (rand-double)
                              z (* (Math/sqrt (* -2.0 (Math/log u1)))
                                   (Math/cos (* 2.0 Math/PI u2)))
                              ;; N(50, 10^2)
                              x (+ 50.0 (* 10.0 z))]
                          (recur (inc i) (conj result x)))))
            result (kde/silverman-test (darr normals) 1 {:n-bootstrap 100})]
        ;; p-value should be relatively high (fail to reject H0: <= 1 mode)
        (is (>= (:p-value result) 0.01)
            "Gaussian unimodal data should not strongly reject single mode")))))

(deftest acr-test-test
  ;; Tests ACR test (Ameijeiras-Alonso et al. 2019) for multimodality.
  ;; Combines critical bandwidth and excess mass for better calibration.
  (testing "acr-test"
    (testing "returns correct structure"
      (let [data (darr (range 0 100))
            result (kde/acr-test data 1 {:n-bootstrap 20})]
        (is (= 1 (:k result)))
        (is (number? (:critical-bandwidth result)))
        (is (number? (:excess-mass result)))
        (is (>= (:excess-mass result) 0) "excess mass should be non-negative")
        (is (number? (:p-value result)))
        (is (<= 0 (:p-value result) 1) "p-value should be between 0 and 1")))

    (testing "unimodal Gaussian data should not reject k=1"
      (let [n 200
            normals (loop [i 0 result []]
                      (if (>= i n)
                        result
                        (let [u1 (max 1e-10 (rand-double))
                              u2 (rand-double)
                              z (* (Math/sqrt (* -2.0 (Math/log u1)))
                                   (Math/cos (* 2.0 Math/PI u2)))
                              x (+ 50.0 (* 10.0 z))]
                          (recur (inc i) (conj result x)))))
            result (kde/acr-test (darr normals) 1 {:n-bootstrap 100})]
        (is (>= (:p-value result) 0.01)
            "Gaussian unimodal data should not strongly reject single mode")))

    (testing "bimodal data should reject k=1"
      ;; Well-separated bimodal data
      (let [cluster1 (repeatedly 100 #(+ -2.0 (* 0.5 (- (rand-double) 0.5))))
            cluster2 (repeatedly 100 #(+ 2.0 (* 0.5 (- (rand-double) 0.5))))
            data (darr (concat cluster1 cluster2))
            result (kde/acr-test data 1 {:n-bootstrap 50})]
        (is (<= (:p-value result) 0.1)
            "Bimodal data should reject single mode hypothesis")))

    (testing "bimodal data should not reject k=2"
      (let [cluster1 (repeatedly 100 #(+ -2.0 (* 0.5 (- (rand-double) 0.5))))
            cluster2 (repeatedly 100 #(+ 2.0 (* 0.5 (- (rand-double) 0.5))))
            data (darr (concat cluster1 cluster2))
            result (kde/acr-test data 2 {:n-bootstrap 50})]
        (is (>= (:p-value result) 0.01)
            "Bimodal data should not reject k=2 hypothesis")))))

(deftest excess-mass-test
  ;; Tests the excess mass statistic (Müller-Sawitzki 1991) for multimodality.
  ;; Verifies the algorithm correctly distinguishes unimodal from multimodal data.
  (testing "excess-mass"
    (testing "returns correct structure"
      (let [data (darr (range 10 110))
            result (kde/excess-mass data 1)]
        (is (= 1 (:k result)))
        (is (= 100 (:n result)))
        (is (number? (:statistic result)))
        (is (>= (:statistic result) 0) "statistic should be non-negative")))

    (testing "handles small data"
      (let [result (kde/excess-mass (darr [1 2 3 4 5]) 1)]
        (is (number? (:statistic result)))))

    (testing "rejects insufficient data"
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"at least 3"
                            (kde/excess-mass (darr [1 2]) 1))))

    (testing "rejects invalid k"
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"at least 1"
                            (kde/excess-mass (darr [1 2 3 4 5]) 0))))

    (testing "unimodal data has small excess mass for k=1"
      ;; Uniform data is clearly unimodal
      (let [data (darr (range 0 100))
            result (kde/excess-mass data 1)]
        (is (< (:statistic result) 0.2)
            "Uniform data should have small excess mass for k=1")))

    (testing "bimodal data has larger excess mass for k=1"
      ;; Two well-separated random clusters
      (let [cluster1 (repeatedly 50 rand) ;; [0, 1)
            cluster2 (repeatedly 50 #(+ 5.0 (rand-double))) ;; [5, 6)
            data (darr (concat cluster1 cluster2))
            em-k1 (:statistic (kde/excess-mass data 1))
            em-k2 (:statistic (kde/excess-mass data 2))]
        (is (> em-k1 0.2)
            (str "Bimodal data should have larger excess mass for k=1, got: " em-k1))
        (is (< em-k2 em-k1)
            "Bimodal data should have smaller excess mass for k=2 than k=1")))

    (testing "handles ties in data via jitter"
      ;; Data with many repeated values
      (let [data (darr (concat (repeat 30 1.0) (repeat 30 5.0) (repeat 30 10.0)))
            result (kde/excess-mass data 1)]
        (is (number? (:statistic result))
            "Should handle ties without error")))

    (testing "statistic increases with more modes"
      ;; Compare unimodal vs bimodal random data for k=1
      (let [unimodal (darr (repeatedly 100 rand))
            bimodal (darr (concat (repeatedly 50 rand)
                                  (repeatedly 50 #(+ 5.0 (rand-double)))))
            em-unimodal (:statistic (kde/excess-mass unimodal 1))
            em-bimodal (:statistic (kde/excess-mass bimodal 1))]
        (is (< em-unimodal em-bimodal)
            "Bimodal data should have larger excess mass than unimodal")))))

(deftest mode-confidence-intervals-test
  ;; Tests mode confidence interval computation.
  (testing "mode-confidence-intervals"
    (testing "returns correct structure"
      (let [data (darr (range 0 100))
            h (kde/isj-bandwidth data)
            grid (double-array (range 0.0 100.0 1.0))
            modes (kde/mode-confidence-intervals data h grid 3
                                                 {:n-bootstrap 20})]
        (is (vector? modes))
        (doseq [mode modes]
          (is (number? (:location mode)))
          (is (number? (:density mode)))
          (is (number? (:ci-lower mode)))
          (is (number? (:ci-upper mode))))))

    (testing "CI lower <= location <= CI upper"
      (let [data (darr (concat (range 40 60) (range 45 55)))
            h (kde/isj-bandwidth data)
            grid (double-array (range 0.0 100.0 1.0))
            modes (kde/mode-confidence-intervals data h grid 1
                                                 {:n-bootstrap 30})]
        (doseq [mode modes]
          (is (<= (:ci-lower mode) (:location mode))
              "CI lower should be <= location")
          (is (<= (:location mode) (:ci-upper mode))
              "location should be <= CI upper"))))))

(deftest locate-modes-test
  ;; Tests locate-modes using critical bandwidth for mode/antimode finding.
  ;; Verifies that modes and antimodes are correctly identified for
  ;; unimodal and bimodal distributions.
  (testing "locate-modes"
    (testing "with unimodal data"
      (let [unimodal (darr (tu/gaussian-samples 100 50.0 10.0))]
        (testing "returns exactly one mode with k=1"
          (let [result (kde/locate-modes unimodal 1 {})]
            (is (= 1 (count (:modes result))))
            (is (pos? (:critical-bandwidth result)))))

        (testing "returns no antimodes for single mode"
          (let [result (kde/locate-modes unimodal 1 {})]
            (is (empty? (:antimodes result)))))))

    (testing "with bimodal data"
      (let [bimodal (darr (concat (tu/gaussian-samples 50 0.0 1.0 1)
                                  (tu/gaussian-samples 50 10.0 1.0 2)))]
        (testing "returns two modes with k=2"
          (let [result (kde/locate-modes bimodal 2 {})]
            (is (= 2 (count (:modes result))))))

        (testing "modes are sorted by location"
          (let [result (kde/locate-modes bimodal 2 {})
                locs (map :location (:modes result))]
            (is (apply < locs) "modes should be in ascending order")))))

    (testing "returns correct structure"
      (let [data (darr (tu/gaussian-samples 100 50.0 10.0))
            result (kde/locate-modes data 1 {})]
        (is (contains? result :modes))
        (is (contains? result :antimodes))
        (is (contains? result :critical-bandwidth))
        (is (vector? (:modes result)))
        (is (vector? (:antimodes result)))
        (is (number? (:critical-bandwidth result)))))

    (testing "mode maps have required keys"
      (let [data (darr (tu/gaussian-samples 100 50.0 10.0))
            result (kde/locate-modes data 1 {})
            mode (first (:modes result))]
        (is (contains? mode :location))
        (is (contains? mode :density))
        (is (number? (:location mode)))
        (is (number? (:density mode)))))))

(deftest gaussian-kde-fft-test
  ;; Tests FFT-based Gaussian KDE matches direct implementation.
  ;; Verifies numerical accuracy of FFT convolution approach.
  (testing "gaussian-kde-fft"
    (testing "matches gaussian-kde-direct for simple data"
      (let [data (darr [1.0 2.0 3.0 4.0 5.0])
            h 1.0
            grid (double-array (range 0.0 6.0 0.1))
            ^doubles fft-result (kde/gaussian-kde-fft data h grid)
            ^doubles direct-result (kde/gaussian-kde-direct data h grid)
            ;; FFT method uses binning approximation, so tolerance is looser
            tolerance 1e-3]
        (is (= (alength fft-result) (alength direct-result)))
        (doseq [i (range (alength fft-result))]
          (is (< (Math/abs (- (aget fft-result i) (aget direct-result i)))
                 tolerance)
              (format "Mismatch at i=%d: FFT=%.6f Direct=%.6f"
                      i (aget fft-result i) (aget direct-result i))))))

    (testing "matches gaussian-kde-direct for Gaussian samples"
      (let [data (darr (tu/gaussian-samples 200 50.0 10.0))
            h (kde/isj-bandwidth data)
            n-grid 256
            grid (double-array (for [i (range n-grid)]
                                 (+ 0.0 (* 100.0 (/ (double i) (dec n-grid))))))
            ^doubles fft-result (kde/gaussian-kde-fft data h grid)
            ^doubles direct-result (kde/gaussian-kde-direct data h grid)
            tolerance 1e-3]
        (doseq [i (range n-grid)]
          (is (< (Math/abs (- (aget fft-result i) (aget direct-result i)))
                 tolerance)
              (format "Mismatch at i=%d: FFT=%.6f Direct=%.6f"
                      i (aget fft-result i) (aget direct-result i))))))

    (testing "matches gaussian-kde-direct for bimodal data"
      (let [data (darr (concat (tu/gaussian-samples 100 20.0 5.0 1)
                               (tu/gaussian-samples 100 80.0 5.0 2)))
            h (kde/isj-bandwidth data)
            n-grid 512
            grid (double-array (for [i (range n-grid)]
                                 (+ -10.0 (* 120.0 (/ (double i) (dec n-grid))))))
            ^doubles fft-result (kde/gaussian-kde-fft data h grid)
            ^doubles direct-result (kde/gaussian-kde-direct data h grid)
            tolerance 1e-3]
        (doseq [i (range n-grid)]
          (is (< (Math/abs (- (aget fft-result i) (aget direct-result i)))
                 tolerance)
              (format "Mismatch at i=%d: FFT=%.6f Direct=%.6f"
                      i (aget fft-result i) (aget direct-result i))))))

    (testing "density integrates to approximately 1"
      (let [data (darr (tu/gaussian-samples 100 50.0 10.0))
            h 5.0
            n-grid 256
            grid (double-array (for [i (range n-grid)]
                                 (+ 0.0 (* 100.0 (/ (double i) (dec n-grid))))))
            ^doubles density (kde/gaussian-kde-fft data h grid)
            dx (/ 100.0 (double (dec n-grid)))
            sum (double (loop [i 0 acc 0.0]
                          (if (< i n-grid)
                            (recur (inc i) (+ acc (aget density i)))
                            acc)))
            total (* dx sum)]
        (is (< (Math/abs (- total 1.0)) 0.05)
            (format "Density should integrate to ~1, got %.4f" total))))

    (testing "produces non-negative densities"
      (let [data (darr (tu/gaussian-samples 100 50.0 10.0))
            h 5.0
            grid (double-array (range 0.0 100.0 0.5))
            ^doubles density (kde/gaussian-kde-fft data h grid)]
        (doseq [i (range (alength density))]
          (is (>= (aget density i) 0.0)
              (format "Density at i=%d should be non-negative" i)))))))

(deftest ^:slow gaussian-kde-fft-performance-test
  ;; Verifies FFT-based KDE completes in reasonable time.
  (testing "gaussian-kde-fft performance"
    (testing "completes KDE of 1000 samples in under 50ms"
      (let [data (darr (tu/gaussian-samples 1000 50.0 10.0))
            h 5.0
            grid (double-array (range 0.0 100.0 0.2))  ; 500 points
            ;; Warm up JIT
            _ (dotimes [_ 50] (kde/gaussian-kde-fft data h grid))
            ;; Time 100 iterations
            start (System/nanoTime)
            _ (dotimes [_ 100] (kde/gaussian-kde-fft data h grid))
            elapsed-ms (/ (- (System/nanoTime) start) 1e6)
            per-call-ms (/ elapsed-ms 100.0)]
        (is (< per-call-ms 50.0)
            (format "KDE via FFT took %.3f ms per call" per-call-ms)))))

  (testing "FFT method is faster than direct for large data"
    (let [data (darr (tu/gaussian-samples 1000 50.0 10.0))
          h 5.0
          grid (double-array (range 0.0 100.0 0.2))  ; 500 points
          ;; Warm up
          _ (dotimes [_ 20] (kde/gaussian-kde-fft data h grid))
          _ (dotimes [_ 20] (kde/gaussian-kde-direct data h grid))
          ;; Time FFT
          start-fft (System/nanoTime)
          _ (dotimes [_ 50] (kde/gaussian-kde-fft data h grid))
          elapsed-fft (- (System/nanoTime) start-fft)
          ;; Time direct
          start-direct (System/nanoTime)
          _ (dotimes [_ 50] (kde/gaussian-kde-direct data h grid))
          elapsed-direct (- (System/nanoTime) start-direct)]
      (is (< elapsed-fft elapsed-direct)
          (format "FFT (%.2f ms) should be faster than direct (%.2f ms)"
                  (/ elapsed-fft 1e6) (/ elapsed-direct 1e6))))))

(deftest ^:slow kde-confidence-bands-performance-test
  ;; Verifies that kde-confidence-bands benefits from FFT optimizations.
  ;; With O(m log m) FFT-based KDE, 200 bootstrap iterations on 500 samples
  ;; should complete in under 5 seconds (vs 30+ seconds with O(n×m) direct).
  (testing "kde-confidence-bands performance"
    (testing "completes 200 bootstrap iterations in under 5 seconds"
      (let [data (darr (tu/gaussian-samples 500 50.0 10.0))
            h (kde/isj-bandwidth data)
            n-grid 256
            grid (double-array (for [i (range n-grid)]
                                 (+ 0.0 (* 100.0 (/ (double i) (dec n-grid))))))
            ;; Warm up JIT with a few iterations
            _ (kde/kde-confidence-bands data h grid {:n-bootstrap 5})
            ;; Time full bootstrap with 200 iterations
            start (System/nanoTime)
            result (kde/kde-confidence-bands data h grid {:n-bootstrap 200})
            elapsed-s (/ (- (System/nanoTime) start) 1e9)]
        (is (map? result) "should return result map")
        (is (= n-grid (alength ^doubles (:lower result))))
        (is (= n-grid (alength ^doubles (:upper result))))
        (is (< elapsed-s 5.0)
            (format "kde-confidence-bands with 200 bootstrap took %.2f s" elapsed-s))))))
