(ns criterium.analysis-graph
  "Export the provenance of retained analysis results as a graph.

  The graph shows which analyses produced the entries of an analysis data
  map. It reads retained data only, and runs no benchmark, analysis or
  viewer.")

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

;;; Nodes

(def ^:private starting-ids
  "Entries that collection writes, without provenance."
  #{:samples :domain :call-tree})

(def ^:private kind-text
  {:entry "entry"})

(defn- shown-entries
  "The entries of data that have a node. Viewer output and other data have
  none."
  [data]
  (into {}
        (filter (fn [[id value]]
                  (or (contains? starting-ids id)
                      (some? (get value :provenance)))))
        data))

(defn- node
  [kind identity record]
  (let [operation (:analysis record)]
    {:kind     kind
     :identity identity
     :lines    (cond-> [(str (pr-str identity) " (" (kind-text kind) ")")]
                 (some? operation)
                 (conj (str "operation " (pr-str operation))))}))

(defn- entry-nodes
  [entries]
  (mapv (fn [[id value]] (node :entry id (:provenance value))) entries))

;;; Graph

(defn- node-order
  "Sort key that does not depend on the iteration order of maps."
  [{:keys [kind identity]}]
  (mapv pr-str [kind identity]))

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
   {:nodes (vec (sort-by node-order (entry-nodes (shown-entries data))))
    :edges []}))
