(ns criterium.analysis-graph.values-test
  (:require
   [clojure.string :as str]
   [clojure.test :refer [deftest is testing]]
   [criterium.analysis-graph.values :as values]))

(deftest values-test
  ;; A label shows a part of a large value and marks the cut. The complete text
  ;; identifies a value. Neither can depend on the iteration order of a map.
  (let [wide (vec (range 100 200))
        deep {:a {:b {:c {:d 1}}}}]
    (testing "print-complete"
      (testing "never cuts a value"
        (doseq [value [wide deep (apply str (repeat 500 "x"))]]
          (is (= value (read-string (values/print-complete value)))))))
    (testing "print-bounded"
      (testing "marks each cut"
        (is (= "[100 101 102 103 104 105 106 107 ...]"
               (values/print-bounded wide)))
        (is (= "{:a {:b {:c #}}}" (values/print-bounded deep)))
        (let [text (values/print-bounded (apply str (repeat 500 "x")))]
          (is (= 120 (count text)))
          (is (str/ends-with? text "x..."))))
      (testing "does not cut a value at the limits"
        (is (= "[1 2 3 4 5 6 7 8]" (values/print-bounded [1 2 3 4 5 6 7 8])))
        (is (= "{:a {:b [1]}}" (values/print-bounded {:a {:b [1]}})))
        ;; The quotes are two of the 120 characters.
        (let [longest (apply str (repeat 118 "x"))]
          (is (= (pr-str longest) (values/print-bounded longest))))))
    (doseq [[fn-name print-value] {"print-complete" values/print-complete
                                   "print-bounded"  values/print-bounded}]
      (testing fn-name
        (testing "sorts maps and sets at each depth"
          (let [ks       (map #(keyword (str "k" %)) (range 10 40))
                ;; These differ only after the cut of a bounded value.
                long-a   [1 2 3 4 5 6 7 8 :a]
                long-b   [1 2 3 4 5 6 7 8 :b]]
            (doseq [[a b] [[(apply array-map (interleave ks ks))
                            (apply array-map
                                   (interleave (reverse ks) (reverse ks)))]
                           [(array-map long-a 1 long-b 2)
                            (array-map long-b 2 long-a 1)]
                           [(apply array-map [:b 1 :a 2]) {:a 2 :b 1}]
                           [[(array-map :b 1 :a 2)] [{:a 2 :b 1}]]
                           [(list (array-map :b 1 :a 2)) '({:a 2 :b 1})]
                           [{(array-map :b 1 :a 2) 1} {{:a 2 :b 1} 1}]]]
              (is (= (print-value a) (print-value b)))))
          (is (= "{:a #{1 2 :b}, [:b] nil}"
                 (print-value {[:b] nil :a #{:b 2 1}}))))))
    (testing "sort-by-text"
      (testing "compares values after the cut of a bounded value"
        (let [prefix (apply str (repeat 120 "x"))
              sorted [(str prefix "a") (str prefix "b")]]
          (is (= sorted
                 (values/sort-by-text vector sorted)
                 (values/sort-by-text vector (reverse sorted)))))))))
