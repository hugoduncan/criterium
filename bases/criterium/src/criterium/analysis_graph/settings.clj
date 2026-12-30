(ns criterium.analysis-graph.settings
  "Label lines for the requested and effective options of an analysis.

  A custom step can record any value. A part of a record that has the wrong
  shape gives no settings."
  (:require
   [clojure.string :as str]
   [criterium.analysis-graph.values :as values]))

(defn- key-ends-with?
  [k suffix]
  (and (keyword? k) (str/ends-with? (name k) suffix)))

(defn- readable-map
  "Value as a map that accepts a lookup of any key, or {} if it is not a map.

  A sorted map can throw for a key of another type."
  [value]
  (if (map? value) (into {} value) {}))

;;; Requests

(defn- shown-by-graph?
  "True if a requested option names the output or an input of the analysis.

  The nodes and edges show these."
  [id input-paths [k value]]
  (and (or (= :id k) (key-ends-with? k "-id"))
       (or (= id value)
           (boolean (some #(or (= % value) (= % [value])) input-paths)))))

(defn- same-elements?
  [a b]
  (= (set a) (set b)))

(defn- same-setting?
  "True if the effective value is the requested one, in any recorded form."
  [requested effective]
  (cond
    (= requested effective)
    true

    (and (number? requested) (number? effective))
    ;; A direct call gives a boxed math warning.
    (apply == [requested effective])

    ;; A regression records only the keys of its models.
    (and (map? requested) (sequential? effective))
    (same-elements? (keys requested) effective)

    (and (coll? requested) (coll? effective))
    (and (or (set? requested) (set? effective))
         (same-elements? requested effective))

    :else
    false))

(defn- overridden?
  "True if the effective value of k is not the requested one."
  [requested k effective]
  (and (contains? requested k)
       (not (same-setting? (get requested k) effective))))

;;; Text

(defn- setting-value
  "The text of a value of k. A user must see each quantile."
  [k value]
  (if (or (= :quantiles k) (key-ends-with? k "-quantiles"))
    (values/print-complete value)
    (values/print-bounded value)))

(defn- effective-text
  [requested [k effective]]
  (str (values/print-bounded k) " "
       (if (overridden? requested k effective)
         (str "requested " (setting-value k (get requested k))
              ", used " (setting-value k effective))
         (setting-value k effective))))

(defn- unrecorded-text
  [[k requested]]
  (str (values/print-bounded k) " requested " (setting-value k requested)
       ", effective value not recorded"))

;;; Lines

(defn- essential?
  "True for a setting that the differences view shows without a request."
  [effective-keys k]
  (or (contains? #{:seed :method :n-bootstrap} k)
      (key-ends-with? k "-method")
      ;; With :n-bootstrap, this is the size of each replicate and not the
      ;; number of them.
      (and (= :bootstrap-size k)
           (not (contains? effective-keys :n-bootstrap)))))

(defn- metric-line
  "A line for the settings of one metric, or nil if there are none to show."
  [shown? requested [path settings]]
  (let [prefix (str "metric " (values/print-complete path))]
    (cond
      (nil? settings)
      nil

      (map? settings)
      (when-some [shown (seq (filter shown? settings))]
        (str prefix ": "
             (str/join "; " (map #(effective-text requested %)
                                 (values/sort-by-text (juxt key) shown)))))

      :else
      (str prefix " not readable"))))

(defn setting-lines
  "Lines for the settings of the analysis that wrote record under id.

  The :differences detail omits the effective options that were not requested,
  except the method, the seed and the resample counts."
  [detail id record input-paths]
  (let [options        (readable-map (:options record))
        requested      (into {}
                             (remove #(shown-by-graph? id input-paths %))
                             (readable-map (:requested record)))
        by-metric      (:by-metric options)
        metrics        (readable-map by-metric)
        effective-keys (into (set (keys options))
                             (comp (map val) (filter map?) (mapcat keys))
                             metrics)
        shown?         (fn [[k _]]
                         (or (= :detailed detail)
                             (contains? requested k)
                             (essential? effective-keys k)))
        ;; The lines by metric show this option.
        general        (cond-> options
                         (not (overridden? requested :by-metric by-metric))
                         (dissoc :by-metric))
        unrecorded     (remove #(contains? effective-keys (key %)) requested)]
    (into []
          cat
          [(->> (concat
                 (map (juxt key #(effective-text requested %))
                      (filter shown? general))
                 (map (juxt key unrecorded-text) unrecorded))
                (values/sort-by-text (juxt first))
                (map second))
           (when-not (or (nil? by-metric) (map? by-metric))
             [":by-metric not readable"])
           (keep #(metric-line shown? requested %)
                 (values/sort-by-text (juxt key) metrics))])))
