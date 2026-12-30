(ns criterium.analysis-graph.values
  "Read, print and sort the values that the labels of an analysis graph show.

  The text does not depend on the print settings of the caller, or on the
  iteration order of maps and sets."
  (:import
   [java.util Locale SortedMap]))

(defn readable-map
  "Value as a map that accepts a lookup of any key, or {} if it is not a map.

  A sorted map can throw for a key of another type."
  [value]
  (if (map? value) (into {} value) {}))

(defn- rebuild
  "Value with its maps and sets put into these empty ones, at each depth."
  [empty-map empty-set value]
  (let [element #(rebuild empty-map empty-set %)
        entry   (fn [[k v]] [(element k) (element v)])]
    (cond
      ;; A record keeps its type and prints its fields in a fixed order.
      (record? value) (into value (map entry) value)
      (map? value)    (into empty-map (map entry) value)
      (set? value)    (into empty-set (map element) value)
      (vector? value) (mapv element value)
      (seq? value)    (sequence (map element) value)
      :else           value)))

(defn same?
  "True if a and b are equal.

  A comparison with a sorted map can throw for keys of another type. This
  compares maps without an order."
  [a b]
  (= (rebuild {} #{} a) (rebuild {} #{} b)))

(defn lookup
  "The value of k in coll, or nil if there is none.

  A lookup in a sorted collection can throw for a key of another type. This
  examines its elements instead, and does not copy it."
  [coll k]
  (cond
    (or (and (map? coll) (sorted? coll)) (instance? SortedMap coll))
    (reduce (fn [_ [coll-key value]]
              (when (same? k coll-key) (reduced value)))
            nil
            coll)

    (sorted? coll)
    (reduce (fn [_ element]
              (when (same? k element) (reduced element)))
            nil
            coll)

    :else
    (get coll k)))

(defn lookup-in
  "The value at path in coll, or nil if there is none."
  [coll path]
  (reduce lookup coll path))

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
  (rebuild (sorted-map-by compare-printed)
           (sorted-set-by compare-printed)
           value))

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

(defn field-text
  "The text of a field, or nil if value does not have the field.

  A field that has the wrong shape is named."
  [value field readable? text-fn]
  (when-some [field-value (lookup value field)]
    (if (readable? field-value)
      (text-fn field-value)
      (str (print-bounded field) " not readable"))))

(defn sort-by-text
  "Sort items by the text of the values that key-fn returns."
  [key-fn items]
  (->> items
       (mapv (fn [item] [(mapv print-complete (key-fn item)) item]))
       (sort-by first)
       (mapv second)))
