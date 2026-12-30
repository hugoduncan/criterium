(ns criterium.analysis-graph.values
  "Read, print and sort the values that the labels of an analysis graph show.

  The text does not depend on the print settings of the caller, or on the
  iteration order of maps and sets."
  (:import
   [java.util Locale]))

(defn readable-map
  "Value as a map that accepts a lookup of any key, or {} if it is not a map.

  A sorted map can throw for a key of another type."
  [value]
  (if (map? value) (into {} value) {}))

(def ^:private bounded-length "Elements of a collection." 8)
(def ^:private bounded-level "Nested collections." 3)
(def ^:private bounded-characters "Characters of the text." 120)

(defn- print-with
  "The readable text of value, for any print settings of the caller."
  [length level value]
  (binding [*print-length*         length
            *print-level*          level
            *print-readably*       true
            *print-dup*            false
            *print-meta*           false
            *print-namespace-maps* false]
    (pr-str value)))

(defn- compare-printed
  [a b]
  (compare (print-with nil nil a) (print-with nil nil b)))

(defn- ordered
  "Value with the elements of its maps and sets in the order of their text.

  Thus the text, and the elements that a cut omits, do not depend on the
  iteration order."
  [value]
  (let [ordered-entry (fn [[k v]] [(ordered k) (ordered v)])]
    (cond
      ;; A record prints its fields in a fixed order.
      (record? value) (into value (map ordered-entry) value)
      (map? value)    (into (sorted-map-by compare-printed)
                            (map ordered-entry)
                            value)
      (set? value)    (into (sorted-set-by compare-printed)
                            (map ordered)
                            value)
      (vector? value) (mapv ordered value)
      (seq? value)    (sequence (map ordered) value)
      :else           value)))

(defn print-complete
  "The full text of value. Use it to identify, compare and sort values."
  [value]
  (print-with nil nil (ordered value)))

(defn print-bounded
  "The text of value, with a mark at each cut of a large value."
  [value]
  (let [text (print-with bounded-length bounded-level (ordered value))
        mark "..."]
    (if (<= (count text) (long bounded-characters))
      text
      (str (subs text 0 (- (long bounded-characters) (count mark))) mark))))

(defn quantity
  "The text of a count of things, with the same separator in all locales."
  [n unit]
  (str (if (integer? n)
         (String/format Locale/ROOT "%,d" (object-array [(biginteger n)]))
         (print-bounded n))
       " " unit (when-not (= 1 n) "s")))

(defn sort-by-text
  "Sort items by the text of the values that key-fn returns."
  [key-fn items]
  (->> items
       (mapv (fn [item] [(mapv print-complete (key-fn item)) item]))
       (sort-by first)
       (mapv second)))
