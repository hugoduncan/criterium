(ns criterium.analysis-graph
  "Export the provenance of retained analysis results as a graph.

  The graph shows which analyses produced the entries of an analysis data
  map. It reads retained data only, and runs no benchmark, analysis or
  viewer."
  (:import
   [java.util Locale]))

;;; Arguments

(def ^:private option-values
  "The permitted values of each option. The first value is the default."
  {:detail     [:detailed :differences]
   :summaries? [false true]})

(defn- check-arguments
  "Throw if the caller supplied data or options that `graph` cannot use."
  [data options]
  (when-not (map? data)
    (throw (ex-info "Analysis data must be a map" {:data data})))
  (when-not (or (nil? options) (map? options))
    (throw (ex-info "Analysis graph options must be a map"
                    {:options options})))
  (doseq [[option value] options]
    (when-not (contains? option-values option)
      (throw (ex-info "Unknown analysis graph option"
                      {:option option
                       :known  (vec (keys option-values))})))
    (when-not (some #(= value %) (option-values option))
      (throw (ex-info "Unknown value of an analysis graph option"
                      {:option option
                       :value  value
                       :known  (option-values option)})))))

;;; Values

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

(defn- print-complete
  "The full text of value. Use it to identify, compare and sort values."
  [value]
  (print-with nil nil (ordered value)))

(defn- print-bounded
  "The text of value, with a mark at each cut of a large value."
  [value]
  (let [text (print-with bounded-length bounded-level (ordered value))
        mark "..."]
    (if (<= (count text) (long bounded-characters))
      text
      (str (subs text 0 (- (long bounded-characters) (count mark))) mark))))

(defn- sort-by-text
  "Sort items by the text of the values that key-fn returns."
  [key-fn items]
  (->> items
       (mapv (fn [item] [(mapv print-complete (key-fn item)) item]))
       (sort-by first)
       (mapv second)))

;;; Records

;; A custom step can record any value. A part that has the wrong shape gives a
;; label line and no edge. A nil part is absent.

(defn- readable-path?
  [path]
  (and (sequential? path) (boolean (seq path))))

(defn- readable-inputs
  "The [role path] pairs of record that can give an edge."
  [record]
  (let [inputs (:inputs record)]
    (when (map? inputs)
      (filterv (fn [[_ path]] (readable-path? path)) inputs))))

(defn- unreadable-lines
  "A label line for each part of record that has the wrong shape."
  [record]
  (let [{:keys [inputs previous]} (when (map? record) record)
        wrong-shape?              #(and (some? %) (not (map? %)))]
    (cond-> []
      (wrong-shape? record)
      (conj "provenance not readable")

      (wrong-shape? inputs)
      (conj "inputs not readable")

      (map? inputs)
      (into (comp (filter (fn [[_ path]]
                            (and (some? path) (not (readable-path? path)))))
                  (map (fn [[role _]]
                         (str "input " (print-bounded role)
                              " not readable"))))
            (sort-by-text (juxt key) inputs))

      (wrong-shape? previous)
      (conj "previous version not readable"))))

;;; Versions

(def ^:private starting-ids
  "Entries that collection writes, without provenance."
  #{:samples :domain :call-tree})

(defn- shown-entries
  "The entries of data that have a node. Viewer output and other data have
  none."
  [data]
  (into {}
        (filter (fn [[id value]]
                  (or (contains? starting-ids id)
                      (some? (get value :provenance)))))
        data))

(defn- reads-id?
  "True if record has an input path that starts at id."
  [record id]
  (boolean (some (fn [[_ path]] (= id (first path)))
                 (readable-inputs record))))

(defn- version
  "The record at position in the chain of id, where 0 is the current one.

  :node is the kind and identity of its node. :previous-node is that of the
  value that it replaced, or nil if the record shows no such value."
  [id ^long position record]
  {:id            id
   :record        record
   :node          (if (zero? position)
                    [:entry id]
                    [:earlier-version [id position]])
   :previous-node (cond
                    (map? (:previous record))
                    [:earlier-version [id (inc position)]]

                    ;; The paths refer to the data before the step, thus the
                    ;; step replaced a value that had no record.
                    (reads-id? record id)
                    [:unrecorded-value id])})

(defn- entry-versions
  "All recorded versions of an entry, from the current one to the earliest."
  [[id value]]
  (loop [versions []
         record   (:provenance value)]
    (let [versions (conj versions (version id (count versions) record))
          previous (:previous record)]
      (if (map? previous)
        (recur versions previous)
        versions))))

(defn- replaced-ids
  "The IDs whose current value replaced another value.

  A reader of such an ID records no version, thus its source is not known."
  [versions]
  (into #{}
        (comp (filter (fn [{:keys [id node record previous-node]}]
                        (and (= [:entry id] node)
                             (or (some? previous-node)
                                 (some? (:previous record))
                                 ;; Collection wrote the first value.
                                 (and (contains? starting-ids id)
                                      (some? record))))))
              (map :id))
        versions))

;;; Sources

(defn- input-source
  "The kind and identity of the node that supplied path to a version.

  The order of the rules is significant: a path can match more than one."
  [{:keys [data entries replaced]} {:keys [id previous-node]} path]
  (let [source-id (first path)]
    (cond
      (= id source-id)               previous-node
      ;; The recorder uses the same test for a present input.
      (not (get-in data path))       [:missing-source path]
      (contains? replaced source-id) [:version-not-recorded source-id]
      (contains? entries source-id)  [:entry source-id]
      :else                          [:path-source path])))

(defn- retained-value
  "The value that data holds for a node, or nil if it holds none."
  [data [kind identity]]
  (case kind
    :entry       (get data identity)
    :path-source (get-in data identity)
    nil))

;;; Sample metadata

(def ^:private sample-types
  "The types of the values that hold measurements."
  [:criterium/metrics-samples
   :criterium/digest
   :criterium/allocation-trace])

(defn- sample-value?
  [value]
  (boolean (some #(isa? (:type value) %) sample-types)))

(defn- quantity
  "The text of a count of things, with the same separator in all locales."
  [n unit]
  (str (if (integer? n)
         (String/format Locale/ROOT "%,d" (object-array [(biginteger n)]))
         (print-bounded n))
       " " unit (when-not (= 1 n) "s")))

(defn- count-line
  "A line for the count in a field, or nil if value does not have the field."
  [value field line-fn]
  (when-some [n (get value field)]
    (if (number? n)
      (line-fn n)
      (str (print-bounded field) " not readable"))))

(defn- sample-count-lines
  "Lines for the recorded counts of a value that holds measurements."
  [{:keys [num-samples batch-size eval-count] :as value}]
  (let [samples    #(quantity % "sample")
        batch      #(str (quantity % "evaluation") " per sample")
        evaluation #(quantity % "evaluation")]
    (if (and (nil? eval-count) (number? num-samples) (number? batch-size))
      [(str (samples num-samples) " × " (batch batch-size) " = "
            ;; The counts are of any number type. A direct call of *' gives a
            ;; boxed math warning.
            (evaluation (apply *' [num-samples batch-size])))]
      (into []
            (keep (fn [[field line-fn]] (count-line value field line-fn)))
            [[:num-samples samples]
             [:batch-size batch]
             [:eval-count evaluation]]))))

(defn- samples-source
  "The node that supplied the :samples input of a version, or nil."
  [context {:keys [record] :as reader}]
  (some (fn [[role path]]
          (when (= :samples role)
            (input-source context reader path)))
        (readable-inputs record)))

(defn- source-shows-counts?
  "True if the counts are on the source of the samples of a version.

  An earlier version retains no result, thus its own source decides."
  [{:keys [data versions] :as context} reader]
  (loop [reader reader]
    (let [[kind _ :as source] (samples-source context reader)]
      (if (= :earlier-version kind)
        (recur (versions source))
        (sample-value? (retained-value data source))))))

(defn- trace-lines
  "Lines for the allocation traces inside an entry that analyses read."
  [{:keys [data trace-paths]} id]
  (into []
        (comp (filter #(= id (first %)))
              (map (fn [path]
                     (str "allocation trace at " (print-complete path)
                          (when-some [line (count-line
                                            (get-in data path)
                                            :eval-count
                                            #(quantity % "evaluation"))]
                            (str ": " line))))))
        trace-paths))

(defn- trace-paths
  "The distinct input paths of versions that give a trace inside an entry."
  [data versions]
  (->> versions
       (into []
             (comp (mapcat (comp readable-inputs :record))
                   (map val)
                   (filter next)
                   (filter #(isa? (:type (get-in data %))
                                  :criterium/allocation-trace))
                   (distinct)))
       (sort-by-text vector)))

;;; Nodes

(defn- title
  "The first label line of a node."
  [kind identity]
  (if (= :earlier-version kind)
    (let [[id position] identity]
      (str (print-complete id) " (earlier version, " position
           " before the current version)"))
    (str (print-complete identity)
         (case kind
           :entry                " (entry)"
           :unrecorded-value     " (earlier value, not recorded)"
           :version-not-recorded " (version not recorded)"
           :path-source          " (path)"
           :missing-source       " (missing source)"))))

(defn- node
  [[kind identity] lines]
  {:kind     kind
   :identity identity
   :lines    (into [(title kind identity)] lines)})

(defn- type-lines
  [value]
  (when-some [value-type (:type value)]
    [(str "type " (print-bounded value-type))]))

(defn- version-node
  [{:keys [data] :as context} {:keys [id record] :as version}]
  (let [source    (:node version)
        operation (:analysis record)
        value     (retained-value data source)]
    (node source
          (into []
                cat
                [(when (some? operation)
                   [(str "operation " (print-bounded operation))])
                 (unreadable-lines record)
                 (type-lines value)
                 (when (and (sample-value? value)
                            (not (source-shows-counts? context version)))
                   (sample-count-lines value))
                 (when (= [:entry id] source)
                   (trace-lines context id))]))))

(defn- source-node
  "A node for a source that is not a version with a record."
  [{:keys [data]} source]
  (let [value (retained-value data source)]
    (node source
          (into []
                cat
                [(type-lines value)
                 (when (sample-value? value)
                   (sample-count-lines value))]))))

(defn- source-nodes
  "The sources of edges that are not versions with a record."
  [context edges]
  (into []
        (comp (map :from)
              (remove (fn [[kind _]] (#{:entry :earlier-version} kind)))
              (distinct)
              (map #(source-node context %)))
        edges))

;;; Edges

(defn- input-edge
  [context reader [role path]]
  (let [[kind _ :as source] (input-source context reader path)
        ;; The nodes of these kinds show the full path.
        show-path? (and (not (#{:path-source :missing-source} kind))
                        (next path))]
    {:kind  :input
     :from  source
     :to    (:node reader)
     :role  role
     :path  path
     :lines [(cond-> (print-bounded role)
               show-path? (str " " (print-complete path)))]}))

(defn- input-edges
  [context versions]
  (into []
        (mapcat (fn [reader]
                  (map #(input-edge context reader %)
                       (readable-inputs (:record reader)))))
        versions))

(defn- version-edge
  [kind text from to]
  {:kind kind :from from :to to :lines [text]})

(defn- replaced-by-edges
  [versions]
  (into []
        (comp (filter :previous-node)
              (map (fn [{:keys [node previous-node]}]
                     (version-edge :replaced-by "replaced by"
                                   previous-node node))))
        versions))

(defn- possible-version-edges
  "Edges from each version of an ID to the node that stands for one of them,
  where an input edge has that node as its source."
  [versions inputs]
  (let [used (into #{} (map :from) inputs)]
    (into []
          (comp (filter #(used [:version-not-recorded (:id %)]))
                (mapcat (fn [{:keys [id node previous-node]}]
                          (map #(vector % [:version-not-recorded id])
                               (cond-> [node]
                                 previous-node (conj previous-node)))))
                ;; An earlier version is also the previous node of the next.
                (distinct)
                (map (fn [[from to]]
                       (version-edge :possible-version "possible version"
                                     from to))))
          versions)))

;;; Graph

(defn graph
  "Return a model of the provenance graph of an analysis data map.

  The model is a map of :nodes and :edges, in a stable order. Each node and
  edge has its label as :lines. The shape of the model can change.

  Options:
    :detail     - :detailed (default) shows all effective settings,
                  :differences omits defaults that were not requested
    :summaries? - when true, add brief results to the labels (default false)

  The options change labels only. Throws ExceptionInfo if data is not a map
  or an option is unknown."
  ([data] (graph data {}))
  ([data options]
   (check-arguments data options)
   (let [entries  (shown-entries data)
         versions (into [] (mapcat entry-versions) entries)
         context  {:data        data
                   :entries     entries
                   :replaced    (replaced-ids versions)
                   :versions    (into {} (map (juxt :node identity)) versions)
                   :trace-paths (trace-paths data versions)}
         inputs   (input-edges context versions)
         edges    (into []
                        cat
                        [inputs
                         (replaced-by-edges versions)
                         (possible-version-edges versions inputs)])
         nodes    (into (mapv #(version-node context %) versions)
                        (source-nodes context edges))]
     {:nodes (sort-by-text (juxt :kind :identity) nodes)
      :edges (sort-by-text (juxt :kind :from :to :role :path) edges)})))
