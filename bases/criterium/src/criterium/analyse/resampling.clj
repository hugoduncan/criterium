(ns criterium.analyse.resampling
  "Reproducible resampling for one invocation of an analysis."
  (:require [criterium.random.interface :as random])
  (:import [java.util SplittableRandom]
           [java.util.concurrent ThreadLocalRandom]))

(defn seed
  "Resolve a seed at execution time, not when compiling the plan."
  ^long [options]
  (long (or (:seed options) (.nextLong (ThreadLocalRandom/current)))))

(defn with-rng
  "Give each resample a distinct generator from a repeatable local stream."
  [options]
  (let [seeds (SplittableRandom. (long (:seed options)))]
    (assoc options
           :rng-factory #(random/make-well-rng-1024a (.nextLong seeds)))))
