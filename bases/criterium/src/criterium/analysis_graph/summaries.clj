(ns criterium.analysis-graph.summaries
  "Label lines for the brief result of an analysis.

  A custom step can retain any value. An absent field gives no text, and is
  never shown as zero. A field that has the wrong shape is named."
  (:require
   [clojure.string :as str]
   [criterium.analysis-graph.values :as values]))

;;; Sources

;; The sources of the samples of an analysis start with the one that it read.
;; Each source after the first supplied the log transform before it. A source
;; is a map with the :record and the retained :value, where known.

(defn- outlier-unit
  "The unit of the outlier counts, or nil if the sources do not show it.

  A digest counts the weights of centroids, which estimate observations."
  [sources]
  (let [value-type (values/lookup (some :value sources) :type)]
    (cond
      (isa? value-type :criterium/digest)          "estimated observation"
      (isa? value-type :criterium/metrics-samples) "sample")))

(defn- origin-scale
  "The scale of values that no analysis wrote, or nil if it is not known."
  [{:keys [record value]}]
  (when (and (some? value)
             (nil? record)
             (nil? (values/lookup value :provenance)))
    (let [batch-size (values/lookup value :batch-size)]
      (cond
        (nil? batch-size)          "sample scale, batch size not recorded"
        (not (number? batch-size)) nil
        (== 1 (double batch-size)) "per evaluation"
        :else                      (str "per batch of "
                                        (values/quantity batch-size
                                                         "evaluation"))))))

(defn- scale
  "The text of the scale of a width or bandwidth."
  [sources]
  (if-some [origin (some-> (peek sources) origin-scale)]
    (str (str/join (repeat (dec (count sources)) "logarithm of ")) origin)
    "scale not determined"))

;;; Fields

(defn- numbers?
  [value]
  (and (sequential? value) (every? number? value)))

(defn- outlier-texts
  [result sources]
  (let [text (fn [counts]
               (let [present  (into {} (filter (comp some? val)) counts)
                     total    (apply +' (vals present))
                     unit     (outlier-unit sources)
                     positive (into {} (filter (comp pos? val)) present)]
                 (when (seq present)
                   (str "outliers: "
                        (if unit
                          (values/quantity total unit)
                          (str (values/print-bounded total)
                               ", unit not determined"))
                        (when (seq positive)
                          (str " " (values/print-bounded positive)))))))]
    [(values/field-text result
                        :outlier-counts
                        #(and (map? %)
                              (every? (some-fn nil? number?) (vals %)))
                        text)]))

(defn- histogram-texts
  [result sources]
  (let [width-text #(str "bin width " (values/print-bounded %)
                         " (" (scale sources) ")")]
    [(values/field-text result :num-bins number? #(values/quantity % "bin"))
     (if (some? (:width result))
       (values/field-text result :width number? width-text)
       (values/field-text result :widths numbers?
                          (fn [widths]
                            (when (and (seq widths) (apply == widths))
                              (width-text (first widths))))))]))

(defn- kde-texts
  [result sources]
  [(values/field-text result :bandwidth number?
                      #(str "bandwidth " (values/print-bounded %)
                            " (" (scale sources) ")"))
   (values/field-text result :grid sequential?
                      #(str "grid size " (values/quantity (count %) "point")))])

(defn- modes-texts
  [result _sources]
  [(values/field-text result :n-modes number? #(values/quantity % "mode"))])

(defn- classification-texts
  [result _sources]
  [(values/field-text result :classification keyword?
                      #(str "classification " (values/print-bounded %)))])

(defn- effective-sample-size-texts
  [result _sources]
  (let [field  :effective-sample-size
        sizes  (get result field)]
    (if (map? sizes)
      [(values/field-text sizes :n-effective number?
                          #(str "effective sample size "
                                (values/print-bounded %)))
       (values/field-text sizes :n-original number?
                          #(str "calculated from "
                                (values/quantity % "sample")))]
      [(values/field-text result field map? identity)])))

(defn- distribution-texts
  [result _sources]
  [(values/field-text result :best-model keyword?
                      #(str "selected distribution "
                            (values/print-bounded %)))])

;;; Metrics

(defn- outlier-results
  "The results by metric path of outliers, which are nested by metric.

  Uses a list of pending values, because a custom result can be deep."
  [outliers]
  (loop [pending (list [[] outliers])
         results {}]
    (if-some [[path value] (first pending)]
      (let [fields (values/readable-map value)]
        (if (contains? fields :outlier-counts)
          (recur (rest pending) (assoc results path fields))
          (recur (into (rest pending)
                       (map (fn [[k v]] [(conj path k) v]))
                       fields)
                 results)))
      results)))

(def ^:private summaries
  "For each type of result, the field that holds the results by metric, and
  the function that gives the texts for one metric."
  {:criterium/outliers
   {:field :outliers :by-metric outlier-results :texts outlier-texts}
   :criterium/histogram
   {:field :histograms :texts histogram-texts}
   :criterium/kde
   {:field :kdes :texts kde-texts}
   :criterium/modes
   {:field :modes :texts modes-texts}
   :criterium/autocorrelation-classification
   {:field :classification-data :texts classification-texts}
   :criterium/effective-sample-size
   {:field :effective-sample-size-data :texts effective-sample-size-texts}
   :criterium/distribution-fit
   {:field :fits :texts distribution-texts}})

(defn- metric-line
  "A line for the result of one metric, or nil if it has no field to show."
  [texts sources [path result]]
  (let [prefix (str "result for metric " (values/print-complete path))]
    (cond
      (nil? result)
      nil

      (map? result)
      (when-some [shown (seq (keep identity
                                   (texts (values/readable-map result)
                                          sources)))]
        (str prefix ": " (str/join ", " shown)))

      :else
      (str prefix " not readable"))))

(defn summary-lines
  "Lines for the retained value of an analysis that read sources.

  A value of another type gives no lines."
  [value sources]
  (when-some [{:keys [field by-metric texts]
               :or   {by-metric identity}}
              (summaries (values/lookup value :type))]
    (let [results (values/lookup value field)]
      (cond
        (nil? results)
        []

        (map? results)
        (into []
              (keep #(metric-line texts sources %))
              (values/sort-by-text (juxt key) (by-metric results)))

        :else
        [(str (values/print-bounded field) " not readable")]))))
