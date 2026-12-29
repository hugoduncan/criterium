(ns criterium.viewer.print.core
  "Print viewer core functions for basic metrics display.

  Provides text output for:
  - metrics, stats, extremes
  - bootstrap statistics
  - samples with outliers
  - outlier counts and significance
  - event stats (class loader, JIT, GC)
  - final GC warnings
  - OS and runtime info
  - histograms, KDE, quantiles"
  (:require
   [clojure.string :as str]
   [criterium.array :as arr]
   [criterium.jvm :as jvm]
   [criterium.metric :as metric]
   [criterium.util.format :as format]
   [criterium.util.helpers :as util]
   [criterium.util.invariant :refer [have have?]]
   [criterium.view :as view]
   [criterium.viewer.common.ascii-chart :as ascii-chart]
   [criterium.viewer.common.core :as core]
   [criterium.viewer.common.shape :as shape]
   [criterium.viewer.print.table :as table]))

(set! *unchecked-math* false)

;;; Label Formatting

(def ^:const label-width
  "Primary label width for print viewer output."
  32)

(def ^:const sublabel-width
  "Secondary/detail label width for print viewer output."
  36)

(def ^:const label-indent
  "Indent width for continuation lines after a label
  (label-width + 2 for ': ')."
  (+ label-width 2))

(def ^:const sublabel-indent
  "Indent width for continuation lines after a sublabel
  (sublabel-width + 2 for ': ')."
  (+ sublabel-width 2))

(def print-table
  "Alias to criterium.viewer.print.table/print-table
  for backwards compatibility."
  table/print-table)

(defn label-str
  "Format a label padded to primary width (32 chars).
  Returns a format-ready string without trailing colon."
  [label]
  (format (str "%" label-width "s") label))

(defn sublabel-str
  "Format a label padded to secondary width (36 chars).
  Returns a format-ready string without trailing colon."
  [label]
  (format (str "%" sublabel-width "s") label))

(defn label-indent-str
  "Return a string of spaces matching label indent width (34 chars).
  Use for continuation lines after a format-label line."
  []
  (format (str "%" label-indent "s") ""))

(defn sublabel-indent-str
  "Return a string of spaces matching sublabel indent width (38 chars).
  Use for continuation lines after a format-sublabel line."
  []
  (format (str "%" sublabel-indent "s") ""))

(defn format-label
  "Format a label with colon at primary width.
  Returns string like '           My Label:'"
  [label]
  (str (label-str label) ":"))

(defn format-sublabel
  "Format a label with colon at secondary width.
  Returns string like '               My Sublabel:'"
  [label]
  (str (sublabel-str label) ":"))

(defn format-labeled-value
  "Format a labeled value for print output.

  Returns string like '           Label: value'.

  Arguments:
    label   - label text (padded to standard width with colon)
    value   - value to display after label
    sublabel? - if true, use secondary width (36), else primary (32)

  Example:
    (println (format-labeled-value \"Elapsed\" \"123 ns\"))
    ;;=>            Elapsed: 123 ns"
  ([label value]
   (format-labeled-value label value false))
  ([label value sublabel?]
   (str (if sublabel? (format-sublabel label) (format-label label))
        " " value)))

;;; Metric Iteration

(defn for-each-metric
  "Iterate over metrics, calling f for each with data present.

  Extracts data from results using each metric's :path. Calls f only when
  data is non-nil. Designed for the common print viewer pattern:
    (doseq [mc metric-configs]
      (when-let [data (get-in results (:path mc))]
        (print-fn mc data)))

  Arguments:
    metric-configs - sequence of metric configs with :path keys
    results        - nested map to look up data from (via get-in)
    f              - function of (metric-config data)

  Returns nil."
  [metric-configs results f]
  (doseq [mc metric-configs]
    (when-let [data (get-in results (:path mc))]
      (f mc data))))

(defn for-each-metric-keyed
  "Iterate over metrics, calling f for each with data present.

  Like for-each-metric but uses (get results path) instead of get-in.
  Use this when the results map has vector paths as keys:
    {[:elapsed-time] {:data ...}}

  Arguments:
    metric-configs - sequence of metric configs with :path keys
    results        - map with path vectors as keys
    f              - function of (metric-config data)

  Returns nil."
  [metric-configs results f]
  (doseq [mc metric-configs]
    (when-let [data (get results (:path mc))]
      (f mc data))))

;;; Analysis Context

(defn get-analysis-context
  "Extract common context for print viewer functions.

  Looks up analysis data from data-map using the ID from view options
  (or default-id), extracts metrics-defs (optionally filtered by
  metric-filter), and computes transforms.

  Arguments:
    id-key       - keyword to look up in view for the analysis ID
    default-id   - fallback ID if not specified in view
    view         - view options map
    data-map     - benchmark data map
    metric-filter - predicate to filter metrics, or nil for no filtering

  Returns map with :analysis-map, :metric-configs, :transforms,
  or nil if no data found."
  [id-key default-id view data-map metric-filter]
  (let [analysis-id (or (get view id-key) default-id)
        analysis-map (data-map analysis-id)]
    (when analysis-map
      (let [metrics-defs (cond-> (:metrics-defs analysis-map)
                           metric-filter (metric/filter-metrics metric-filter))
            metric-configs (metric/all-metric-configs metrics-defs)
            transforms (util/get-transforms data-map analysis-id)]
        {:analysis-map analysis-map
         :metric-configs metric-configs
         :transforms transforms}))))

;;; Metrics

(defn print-metrics
  [metrics metrics->values]
  (doseq [m metrics]
    (when-let [a (metrics->values (:path m))]
      (when-let [v (arr/first-element a)]
        (println
         (format-labeled-value
          (:label m)
          (if (number? v)
            (format/format-value (:dimension m) (* v (:scale m)))
            v)
          :sublabel))))))

(defmethod view/metrics* :print
  [_ {:keys [samples-id]} data-map]
  (let [samples-id (or samples-id :samples)
        metrics-samples (data-map samples-id)
        metrics-defs (:metrics-defs metrics-samples)
        metric-configs (metric/all-metric-configs metrics-defs)]
    (print-metrics metric-configs (util/metric->values metrics-samples))))

;;; Stats

(defn print-stat
  [metric stat transforms]
  (when (:mean stat)
    (let [stat (util/transform-vals-> stat transforms)
          [scale unit] (format/scale
                        (:dimension metric)
                        (* (:scale metric) (:mean stat)))
          scale (* scale (:scale metric))]
      (println
       (format
        "%s %s %s  3σ [%s %s]  min %s"
        (format-label (:label metric))
        (format/format-scaled (:mean stat) scale)
        unit
        (format/format-scaled (:mean-minus-3sigma stat) scale)
        (format/format-scaled (:mean-plus-3sigma stat) scale)
        (format/format-scaled (:min-val stat) scale))))))

(defn print-stats
  [metrics stats transforms]
  (for-each-metric metrics stats #(print-stat %1 %2 transforms)))

(defmethod view/stats* :print
  [_ {:keys [stats-id metric-ids]} data-map]
  (let [stats-id (or stats-id :stats)
        stats-map (data-map stats-id)]
    (when stats-map
      (let [metrics-defs (-> (:metrics-defs stats-map)
                             (metric/select-metrics metric-ids))
            metric-configs (metric/all-metric-configs metrics-defs)]
        (print-stats
         metric-configs
         (util/stats stats-map)
         (util/get-transforms data-map stats-id))))))

;;; Extremes

(defn print-extreme
  "Print min and max values for a metric in spread format.
  Output: '{label} extremes [min max] unit'"
  [metric stat transforms]
  (when (and (:min-val stat) (:max-val stat))
    (let [stat (util/transform-vals-> stat transforms)
          [scale unit] (format/scale
                        (:dimension metric)
                        (* (:scale metric) (:min-val stat)))
          scale (* scale (:scale metric))]
      (println
       (format "%s [%.3g %.3g] %s"
               (format-sublabel (str (:label metric) " extremes"))
               (* scale (:min-val stat))
               (* scale (:max-val stat))
               unit)))))

(defn print-extremes
  "Print min/max extremes for all metrics.
  Each metric gets its own line with 'label extremes' format."
  [metrics stats transforms]
  (for-each-metric metrics stats #(print-extreme %1 %2 transforms)))

(defmethod view/extremes* :print
  [_ {:keys [stats-id metric-ids]} data-map]
  (let [stats-id (or stats-id :stats)
        stats-map (data-map stats-id)]
    (when stats-map
      (let [metrics-defs (-> (:metrics-defs stats-map)
                             (metric/select-metrics metric-ids))
            metric-configs (metric/all-metric-configs metrics-defs)]
        (print-extremes
         metric-configs
         (util/stats stats-map)
         (util/get-transforms data-map stats-id))))))

;;; Event Stats

(defn print-event-stats-metrics
  [event-stats metric ms]
  (let [sample-count-path
        (conj (vec (butlast (:path (first ms)))) :sample-count)]
    (when (and sample-count-path
               (pos? (event-stats sample-count-path)))
      (let [vals (mapv
                  (fn [m]
                    (format/format-value
                     (:dimension m)
                     (* (get event-stats (:path m))
                        (:scale m))))
                  (conj ms {:path sample-count-path
                            :dimension :count
                            :scale 1}))]
        (println (apply format (:summary metric) (:label metric) vals))))))

(defn print-event-stats
  [metrics-defs event-stats]
  {:pre [event-stats]}
  (doseq [[_k metric] metrics-defs]
    (if-let [groups (:groups metric)]
      (print-event-stats groups event-stats)
      (print-event-stats-metrics event-stats metric (:values metric)))))

(defmethod view/event-stats* :print
  [_ {:keys [event-stats-id]} data-map]
  (let [event-stats-id (or event-stats-id :event-stats)
        event-stats-map (data-map event-stats-id)]
    (when event-stats-map
      (let [metrics-defs (-> (:metrics-defs event-stats-map)
                             (metric/filter-metrics
                              (metric/type-pred :event)))
            event-stats (util/event-stats event-stats-map)]
        (print-event-stats metrics-defs event-stats)))))

;;; Bootstrap Stats

(def ^:private default-bootstrap-stats
  "Default statistics shown by bootstrap-stats view."
  #{:median :spread})

(defn print-bootstrap-stat
  "Print bootstrap statistics for a metric.

  The show-stats set controls which statistics are displayed:
    :median - Median with 95% CI
    :mean   - Mean with 95% CI
    :spread - p10-p90 percentile spread

  Default shows :median and :spread."
  [metric
   {:keys [mean quantiles]}
   transforms
   show-stats]
  (let [{:keys [dimension label]} metric
        tform #(util/transform-sample-> % transforms)
        mean-val (tform (:point-estimate mean))
        [scale units] (format/scale dimension (* (:scale metric) mean-val))
        mean-ci (:estimate-quantiles mean)
        median-est (get quantiles 0.5)
        median-ci (:estimate-quantiles median-est)
        p10-est (get quantiles 0.1)
        p90-est (get quantiles 0.9)
        scale (* (:scale metric) scale)
        show-stats (if (seq show-stats)
                     (set show-stats)
                     default-bootstrap-stats)]
    (when (and (show-stats :median) median-est (seq median-ci))
      (println
       (format "%s %.3g %s CI [%.3g %.3g] (%.3f %.3f)"
               (format-sublabel (str label " median"))
               (* scale (tform (:point-estimate median-est)))
               units
               (* scale (tform (-> median-ci first :value)))
               (* scale (tform (-> median-ci second :value)))
               (-> median-ci first :alpha)
               (-> median-ci second :alpha))))
    (when (show-stats :mean)
      (println
       (format "%s %.3g %s CI [%.3g %.3g] (%.3f %.3f)"
               (format-sublabel (str label " mean"))
               (* scale mean-val)
               units
               (* scale (tform (-> mean-ci first :value)))
               (* scale (tform (-> mean-ci second :value)))
               (-> mean-ci first :alpha)
               (-> mean-ci second :alpha))))
    (when (and (show-stats :spread) p10-est p90-est)
      (println
       (format "%s [%.3g %.3g] %s (10th-90th percentile)"
               (format-sublabel (str label " spread"))
               (* scale (tform (:point-estimate p10-est)))
               (* scale (tform (:point-estimate p90-est)))
               units)))))

(defn print-bootstrap-stats
  "Print bootstrap statistics for all metrics.

  View options:
    :bootstrap-stats-id - key for bootstrap data (default :bootstrap-stats)
    :show-stats         - set of stats to display: #{:median :mean :spread}
                          Default: #{:median :spread}"
  [view data-map]
  (when-let [{:keys [analysis-map metric-configs transforms]}
             (get-analysis-context
              :bootstrap-stats-id
              :bootstrap-stats
              view
              data-map
              nil)]
    (let [bootstrap (util/bootstrap analysis-map)
          show-stats (:show-stats view)]
      (for-each-metric metric-configs bootstrap
                       #(print-bootstrap-stat %1 %2 transforms show-stats)))))

(defmethod view/bootstrap-stats* :print
  [_ view data-map]
  (print-bootstrap-stats view data-map))

;;; Final GC Warnings

(defn print-final-gc-warnings
  [{:keys [final-gc-id samples-id warn-threshold]} data-map]
  {:pre [(number? warn-threshold)]}
  (let [final-gc-id (or final-gc-id :final-gc)
        samples-id (or samples-id :samples)
        metrics-samples (data-map samples-id)
        metrics-deps (:metrics-deps metrics-samples)
        gc-metric-configs (metric/all-metric-configs
                           (select-keys
                            metrics-deps
                            [:elapsed-time :garbage-collector]))
        metric (first gc-metric-configs)
        gc-time-metrics (->> (next gc-metric-configs)
                             (filterv #(= :time (:dimension %))))
        metric->values (util/metric->values metrics-samples)
        total (* (:scale metric)
                 (arr/sum (metric->values [:elapsed-time])))
        gc-samples (-> data-map final-gc-id util/metric->values)
        total-gc (reduce
                  +
                  (mapv
                   (fn [m]
                     (* (:scale m) (arr/sum (gc-samples (:path m)))))
                   gc-time-metrics))
        frac (/ total-gc total)]
    (when (and total-gc (> frac warn-threshold))
      (println (format "Final GC ran for %s, %.1f%% of total sampling time (%s)"
                       (format/format-value :time total-gc)
                       (* frac 100)
                       (format/format-value :time total))))))

(defmethod view/final-gc-warnings* :print
  [_ view data-map]
  (print-final-gc-warnings view data-map))

;;; Outliers

(defn- skewness-classification
  "Classify skewness based on medcouple value.
  Returns a keyword indicating the type and degree of skewness."
  [^double mc]
  (cond
    (< mc -0.6) :strongly-left-skewed
    (< mc -0.2) :moderately-left-skewed
    (< mc -0.05) :slightly-left-skewed
    (<= mc 0.05) :symmetric
    (<= mc 0.2) :slightly-right-skewed
    (<= mc 0.6) :moderately-right-skewed
    :else :strongly-right-skewed))

(defn- format-outlier-method
  "Format outlier detection method for display."
  [method]
  (case method
    :medcouple "medcouple-adjusted boxplot"
    :tukey "Tukey boxplot"
    (str method)))

(defn print-outlier-count
  "Print outlier counts for a metric.
  When show-medcouple? is true, also displays the medcouple value and skewness
  classification if available."
  [metric-config num-samples outliers show-medcouple?]
  (let [outlier-counts (:outlier-counts outliers)
        sum (reduce + (vals outlier-counts))
        mc (:medcouple outliers)
        method (:outlier-method outliers)]
    (when (pos? sum)
      (util/report "%s Found %d outliers in %d samples (%.3g %%)%s\n"
                   (format-sublabel (:label metric-config))
                   (long sum)
                   (long num-samples)
                   (* 100.0 (/ sum num-samples))
                   (if method (str " [" (format-outlier-method method) "]") ""))
      (doseq [[c v] (->> outlier-counts
                         (filterv #(pos? (val %))))]
        (util/report
         "                                     %12s\t %d (%2.4f %%)\n"
         (name c) (long v) (* 100.0 (/ v num-samples))))
      (when (and show-medcouple? mc)
        (let [classification (skewness-classification mc)]
          (util/report "%s medcouple %.4f (%s)\n"
                       (format-sublabel (:label metric-config))
                       mc
                       (shape/format-classification classification)))))))

(defn print-outlier-counts
  "Print outlier counts for all metrics.
  Options:
    :outliers-id - key for outliers in data-map (default :outliers)
    :show-medcouple - if true, display medcouple and skewness classification"
  [{:keys [outliers-id show-medcouple]
    :or {show-medcouple true}
    :as _view}
   data-map]
  (let [outliers-id (or outliers-id :outliers)
        outliers-map (data-map outliers-id)
        metrics-defs (:metrics-defs outliers-map)
        metric-configs (metric/all-metric-configs metrics-defs)
        num-samples (have (:num-samples outliers-map))
        outliers (util/outliers outliers-map)]
    (for-each-metric metric-configs outliers
                     #(print-outlier-count %1 num-samples %2 show-medcouple))))

(defmethod view/outlier-counts* :print
  [_ view data-map]
  (print-outlier-counts view data-map))

(defn print-outlier-significance
  [metric-config outlier-significance]
  {:pre [(have? outlier-significance)]}
  (let [labels {:unaffected "unaffected"
                :slight "slightly inflated"
                :moderate "moderately inflated"
                :severe "severely inflated"}]
    (util/report "%s Variance contribution from outliers : %.3g %%"
                 (:label metric-config)
                 (* (:significance outlier-significance) 100.0))
    (util/report "%s Variance is %s by outliers\n"
                 (:label metric-config)
                 (-> outlier-significance :effect labels))))

(defn print-outlier-significances
  [view data-map]
  (when-let [{:keys [analysis-map metric-configs]}
             (get-analysis-context
              :outlier-significance-id
              :outlier-significance
              view
              data-map
              (metric/type-pred :quantitative))]
    (let [outlier-sig (util/outlier-significance analysis-map)
          filtered-metrics (for [m metric-configs
                                 :let [data (get-in outlier-sig (:path m))]
                                 :when (:significance data)]
                             [m data])]
      (when (seq filtered-metrics)
        (doseq [[m data] filtered-metrics]
          (print-outlier-significance m (have seq data {:metric m})))))))

(defmethod view/outlier-significance* :print
  [_ view data-map]
  (print-outlier-significances view data-map))

;;; Samples

(defn- print-samples-with-outliers
  [metric->values transforms outliers metric]
  (let [path (:path metric)
        values (metric->values path)
        outlier-data (get-in outliers path)]
    (doseq [[i v] (sort-by first (:outliers outlier-data))]
      (println
       (format "%s[%5d] %s %s"
               (sublabel-str "")
               i
               (format/format-value
                (:dimension metric)
                (* (:scale metric)
                   (util/transform-sample-> (arr/get-at values i) transforms)))
               (name v))))))

(defn- render-sample-chart
  "Render an ASCII scatter plot of sample values by index.
  Returns vector of strings representing the chart."
  [metric->values transforms metric-config chart-width chart-height]
  (let [path (:path metric-config)
        values (metric->values path)
        n (arr/length values)
        scale (:scale metric-config)
        points (arr/indexed-dfold
                values
                (fn [acc ^long idx ^double val]
                  (conj acc [(double idx)
                             (*
                              scale
                              (util/transform-sample-> val transforms))]))
                [])]
    (when (pos? n)
      (ascii-chart/render-chart
       points
       {:width chart-width
        :height chart-height
        :dimension (:dimension metric-config)
        :title (str (:label metric-config) " samples")
        :x-label "sample index"
        :y-label (:label metric-config)}))))

(defmethod view/samples* :print
  [_ {:keys [samples-id outliers-id show-chart chart-width chart-height]
      :or {show-chart false
           chart-width 80
           chart-height 15}
      :as _view}
   data-map]
  (let [samples-id (or samples-id :samples)
        outliers-id (or outliers-id :outliers)
        metrics-samples (data-map samples-id)
        outliers (data-map outliers-id)
        metrics-defs (-> (:metrics-defs outliers)
                         (metric/filter-metrics
                          (metric/type-pred :quantitative)))
        metric-configs (metric/all-metric-configs metrics-defs)
        transforms (util/get-transforms data-map samples-id)]

    (println
     (format "%s %d samples with batch-size %d"
             (format-label "Samples")
             (:num-samples metrics-samples) (:batch-size metrics-samples)))
    (when outliers
      (doseq [metric metric-configs]
        (println (str (sublabel-str "") (:label metric)))
        (print-samples-with-outliers
         (util/metric->values metrics-samples)
         transforms
         (util/outliers outliers)
         metric))
      (println))

    ;; Render chart if requested
    (when show-chart
      (doseq [metric metric-configs]
        (when-let [chart-lines (render-sample-chart
                                (util/metric->values metrics-samples)
                                transforms
                                metric
                                chart-width
                                chart-height)]
          (doseq [line chart-lines]
            (println line))
          (println))))))

;;; Collect Plan

(defmethod view/collect-plan* :print
  [_ _view data-map]
  (let [warmup (some-> data-map :warmup)
        est (some-> data-map :estimation)
        samples (-> data-map :samples)
        fmt-val (fn [label n bs evals]
                  (format "%s %d samples with batch-size %d (%d evaluations)"
                          (format-sublabel label) n bs evals))]
    (println
     (fmt-val "Sample Scheme"
              (:num-samples samples)
              (:batch-size samples)
              (:eval-count samples)))
    (when warmup
      (println
       (fmt-val "Warmup"
                (:num-samples warmup) (:batch-size warmup)
                (* (:num-samples warmup) (:batch-size warmup)))))
    (when est
      (println
       (fmt-val "Estimation"
                (:num-samples est) (:batch-size est)
                (* (:num-samples est) (:batch-size est)))))))

;;; Histogram

(defmethod view/histogram* :print
  [_ {:keys [histogram-id] :as _view} data-map]
  (let [histogram-id (or histogram-id :histograms)
        histograms (util/lookup-data data-map histogram-id)
        metrics-defs (-> (:metrics-defs histograms)
                         (metric/filter-metrics
                          (metric/type-pred :quantitative)))
        metric-configs (metric/all-metric-configs metrics-defs)
        transforms (util/get-transforms data-map histogram-id)
        histograms (->> metric-configs
                        (mapv
                         #(core/histogram
                           (have
                            some?
                            ((:histograms histograms) (:path %))
                            {:keys (keys (:histograms histograms))
                             :path %})
                           transforms
                           %)))]
    (doseq [h histograms]
      (println
       (format "%s %s Histogram"
               (format-label (-> h :metric-config :label))
               (-> h :unit)))
      (let [max-count (double (apply max 1 (:counts h)))
            bar-width (long 20)]
        (run!
         (fn [[x bin-count density]]
           (println
            (format "%s %-7.3f %5d  %-7.3g  %s"
                    (label-indent-str) x (long bin-count) density
                    (core/ascii-bar bin-count max-count bar-width))))
         (mapv vector (:centers h) (:counts h) (:density h))))
      (println))))

;;; KDE

(defn- format-kde-mode
  "Format a single mode for display with significance indicator."
  [mode metric-config transforms]
  (let [{:keys [location density ci-lower ci-upper significant?]} mode
        {:keys [dimension scale]} metric-config
        loc (util/transform-sample-> location transforms)
        ci-lo (when ci-lower (util/transform-sample-> ci-lower transforms))
        ci-hi (when ci-upper (util/transform-sample-> ci-upper transforms))
        sig-marker (if significant? "*" "")]
    [(str (format/format-value dimension (* scale loc)) sig-marker)
     (format "%.4g" density)
     (if ci-lo (format/format-value dimension (* scale ci-lo)) "-")
     (if ci-hi (format/format-value dimension (* scale ci-hi)) "-")]))

(defn- print-kde-metric
  "Print KDE summary for a single metric.
  Optional modes from separate analysis."
  [metric-config kde-data modes-data transforms]
  (let [{:keys [bandwidth n]} kde-data
        {:keys [label dimension scale]} metric-config
        bw (util/transform-sample-> bandwidth transforms)
        modes (when modes-data (:modes modes-data))
        n-modes (when modes-data (:n-modes modes-data))
        test-results (when modes-data (:test-results modes-data))]
    (println (format "%s KDE (n=%d)" (format-label label) n))
    (println (format "%s bandwidth: %s"
                     (label-indent-str)
                     (format/format-value dimension (* scale bw))))
    (when (seq modes)
      (println (format "%s modes: %d (validated: %s)"
                       (label-indent-str) (count modes) (or n-modes "?")))
      (println (format
                "%s %12s %12s %12s %12s"
                (label-indent-str)
                "Location"
                "Density"
                "CI Lower"
                "CI Upper"))
      (doseq [mode modes]
        (let [[loc dens ci-lo ci-hi]
              (format-kde-mode mode metric-config transforms)]
          (println (format "%s %12s %12s %12s %12s"
                           (label-indent-str) loc dens ci-lo ci-hi))))
      (when test-results
        (let [{:keys [method p-values]} test-results
              method-name (case method
                            :acr "ACR"
                            :silverman "Silverman"
                            (name method))]
          (println
           (format "%s %s test p-values:" (label-indent-str) method-name))
          (doseq [k (sort (keys p-values))]
            (println
             (format
              "%s k=%d: p=%.4f"
              (sublabel-str "")
              k
              (get p-values k)))))))
    (println)))

(defmethod view/kde* :print
  [_ {:keys [kde-id modes-id] :as _view} data-map]
  (let [kde-id (or kde-id :kde)
        modes-id (or modes-id :modes)
        kde-map (get data-map kde-id)
        modes-map (get data-map modes-id)]
    (when kde-map
      (let [metrics-defs (-> (:metrics-defs kde-map)
                             (metric/filter-metrics
                              (metric/type-pred :quantitative)))
            metric-configs (metric/all-metric-configs metrics-defs)
            transforms (util/get-transforms data-map kde-id)
            kdes (:kdes kde-map)
            all-modes (when modes-map (:modes modes-map))]
        (for-each-metric-keyed
         metric-configs kdes
         (fn [mc kde-data]
           (let [modes-data (when all-modes (get all-modes (:path mc)))]
             (print-kde-metric mc kde-data modes-data transforms))))))))

;;; Quantiles

(defmethod view/quantiles* :print
  [_ {:keys [quantiles-id]} data-map]
  (let [quantiles-id (or quantiles-id :quantiles)
        quantiles-map (util/get-quantiles-entry data-map quantiles-id)
        metrics-defs (:metrics-defs quantiles-map)
        metric-configs (metric/all-metric-configs metrics-defs)
        transforms (util/get-transforms data-map quantiles-id)
        table (core/quantiles
               metric-configs
               (util/quantiles quantiles-map)
               transforms)]
    (doseq [vs table]
      (let [ks (sort (keys (dissoc vs :metric)))
            pks (filterv #{0.25 0.5 0.75} ks)
            oks (into [] (remove #{0.25 0.5 0.75}) ks)]
        (println
         (format "%22s Quantiles: %s"
                 (:metric vs)
                 (str/join ", " (mapv #(str % " " (vs %)) pks))))
        (doseq [ok oks]
          (println (format "%32s  %3.3g %s" "" ok (vs ok))))))))

;;; OS

(defmethod view/os* :print
  [_ _ _sampled]
  (let [ks [:arch :name :version :available-processors]]
    (apply println
           (-> (map
                #(%1 (jvm/os-details))
                ks)
               vec (conj "cpu(s)")))))

;;; Runtime

(defmethod view/runtime* :print
  [_ _ _sampled]
  (let [runtime-details (jvm/runtime-details)]
    (apply println (map #(%1 runtime-details) [:vm-name :vm-version]))
    (apply println "Runtime arguments:"
           (:input-arguments runtime-details))))

;;; Sample Percentiles

(defn- render-sample-percentiles-chart
  "Render an ASCII chart of sample percentiles.
  X-axis: percentile rank (0-100), Y-axis: sample value.
  Returns vector of strings representing the chart."
  [metric->values transforms metric-config chart-width chart-height]
  (let [path (:path metric-config)
        values (metric->values path)
        scale (:scale metric-config)
        ;; Transform values
        transformed (arr/dmap values
                              (fn ^double [^double x]
                                (*
                                 scale
                                 (util/transform-sample-> x transforms))))
        sorted-arr (arr/sorted transformed)
        n (arr/length sorted-arr)]
    (when (pos? n)
      (let [points (arr/indexed-dfold
                    sorted-arr
                    (fn [acc ^long idx ^double val]
                      (let [percentile (if (= n 1)
                                         50.0
                                         (*
                                          100.0
                                          (/ (double idx) (double (dec n)))))]
                        (conj acc [percentile val])))
                    [])]
        (ascii-chart/render-chart
         points
         {:width chart-width
          :height chart-height
          :dimension (:dimension metric-config)
          :title (str (:label metric-config) " percentiles")
          :x-label "percentile"
          :y-label (:label metric-config)})))))

(defmethod view/sample-percentiles* :print
  [_ {:keys [samples-id chart-width chart-height]
      :or {chart-width 80
           chart-height 15}
      :as _view}
   data-map]
  (let [samples-id (or samples-id :samples)
        metrics-samples (data-map samples-id)
        metrics-defs (-> (:metrics-defs metrics-samples)
                         (metric/filter-metrics
                          (metric/type-pred :quantitative)))
        metric-configs (metric/all-metric-configs metrics-defs)
        transforms (util/get-transforms data-map samples-id)]
    (doseq [metric metric-configs]
      (when-let [chart-lines (render-sample-percentiles-chart
                              (util/metric->values metrics-samples)
                              transforms
                              metric
                              chart-width
                              chart-height)]
        (doseq [line chart-lines]
          (println line))
        (println)))))

;;; Sample Diffs

(defn- render-sample-diffs-chart
  "Render an ASCII chart of sorted unique differences from minimum.
  X-axis: index, Y-axis: difference from minimum value.
  Returns vector of strings representing the chart."
  [metric->values transforms metric-config chart-width chart-height]
  (let [path (:path metric-config)
        values (metric->values path)
        scale (:scale metric-config)
        ;; Transform and sort values
        transformed (arr/dmap values
                              (fn ^double [^double x]
                                (*
                                 scale
                                 (util/transform-sample-> x transforms))))
        sorted-arr (arr/sorted transformed)
        n (arr/length sorted-arr)]
    (when (pos? n)
      (let [min-val (arr/first-double sorted-arr)
            ;; Compute unique differences from minimum
            diffs (->> (arr/dfold
                        sorted-arr
                        (fn [acc ^double v]
                          (conj acc (- v min-val)))
                        [])
                       distinct
                       vec)
            points (mapv (fn [idx diff] [(double idx) diff])
                         (range)
                         diffs)]
        (when (seq points)
          (ascii-chart/render-chart
           points
           {:width chart-width
            :height chart-height
            :dimension (:dimension metric-config)
            :title (str (:label metric-config) " differences from minimum")
            :x-label "index"
            :y-label "diff"}))))))

(defmethod view/sample-diffs* :print
  [_ {:keys [samples-id chart-width chart-height]
      :or {chart-width 80
           chart-height 15}
      :as _view}
   data-map]
  (let [samples-id (or samples-id :samples)
        metrics-samples (data-map samples-id)
        metrics-defs (-> (:metrics-defs metrics-samples)
                         (metric/filter-metrics
                          (metric/type-pred :quantitative)))
        metric-configs (metric/all-metric-configs metrics-defs)
        transforms (util/get-transforms data-map samples-id)]
    (doseq [metric metric-configs]
      (when-let [chart-lines (render-sample-diffs-chart
                              (util/metric->values metrics-samples)
                              transforms
                              metric
                              chart-width
                              chart-height)]
        (doseq [line chart-lines]
          (println line))
        (println)))))
