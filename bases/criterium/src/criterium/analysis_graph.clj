(ns criterium.analysis-graph
  "Export the provenance of retained analysis results as a graph.

  The graph shows which analyses produced the entries of an analysis data
  map. It reads retained data only, and runs no benchmark, analysis or
  viewer."
  (:require
   [criterium.analysis-graph.dot-text :as dot-text]
   [criterium.analysis-graph.settings :as settings]
   [criterium.analysis-graph.summaries :as summaries]
   [criterium.analysis-graph.values :as values]))

;;; Arguments

(def ^:private option-values
  "The permitted values of each option."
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

;;; Records

;; A custom step can record any value. A part that has the wrong shape gives a
;; label line and no edge. A nil part is absent.

(defn- readable-path?
  [path]
  (and (sequential? path) (boolean (seq path))))

(defn- readable-inputs
  "The [role path] pairs of record that can give an edge."
  [record]
  (let [inputs (values/lookup record :inputs)]
    (when (map? inputs)
      (filterv (fn [[_ path]] (readable-path? path)) inputs))))

(defn- unreadable-lines
  "A label line for each part of record that has the wrong shape."
  [record]
  (let [part         #(when (map? record) (values/lookup record %))
        inputs       (part :inputs)
        previous     (part :previous)
        requested    (part :requested)
        options      (part :options)
        wrong-shape? #(and (some? %) (not (map? %)))]
    (cond-> []
      (wrong-shape? record)
      (conj "provenance not readable")

      (wrong-shape? inputs)
      (conj "inputs not readable")

      (map? inputs)
      (into (comp (filter (fn [[_ path]]
                            (and (some? path) (not (readable-path? path)))))
                  (map (fn [[role _]]
                         (str "input " (values/print-bounded role)
                              " not readable"))))
            (values/sort-by-text (juxt key) inputs))

      (wrong-shape? previous)
      (conj "previous version not readable")

      (wrong-shape? requested)
      (conj "requested options not readable")

      (wrong-shape? options)
      (conj "options not readable"))))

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
                      (some? (values/lookup value :provenance)))))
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
                    (map? (values/lookup record :previous))
                    [:earlier-version [id (inc position)]]

                    ;; The paths refer to the data before the step, thus the
                    ;; step replaced a value that had no record.
                    (reads-id? record id)
                    [:unrecorded-value id])})

(defn- entry-versions
  "All recorded versions of an entry, from the current one to the earliest."
  [[id value]]
  (loop [versions []
         record   (values/lookup value :provenance)]
    (let [versions (conj versions (version id (count versions) record))
          previous (values/lookup record :previous)]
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
                                 (some? (values/lookup record :previous))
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
      (= id source-id)                   previous-node
      ;; The recorder uses the same test for a present input.
      (not (values/lookup-in data path)) [:missing-source path]
      (contains? replaced source-id)     [:version-not-recorded source-id]
      (contains? entries source-id)      [:entry source-id]
      :else                              [:path-source path])))

(defn- retained-value
  "The value that data holds for a node, or nil if it holds none."
  [data [kind identity]]
  (case kind
    :entry       (values/lookup data identity)
    :path-source (values/lookup-in data identity)
    nil))

;;; Sample metadata

(def ^:private sample-types
  "The types of the values that hold measurements."
  [:criterium/metrics-samples
   :criterium/digest
   :criterium/allocation-trace])

(defn- sample-value?
  [value]
  (let [value-type (values/lookup value :type)]
    (boolean (some #(isa? value-type %) sample-types))))

(defn- sample-count-lines
  "Lines for the recorded counts of a value that holds measurements."
  [value]
  (let [num-samples (values/lookup value :num-samples)
        batch-size  (values/lookup value :batch-size)
        eval-count  (values/lookup value :eval-count)
        samples     #(values/quantity % "sample")
        batch       #(str (values/quantity % "evaluation") " per sample")
        evaluation  #(values/quantity % "evaluation")]
    (if (and (nil? eval-count) (number? num-samples) (number? batch-size))
      [(str (samples num-samples) " × " (batch batch-size) " = "
            ;; The counts are of any number type. A direct call of *' gives a
            ;; boxed math warning.
            (evaluation (apply *' [num-samples batch-size])))]
      (into []
            (keep (fn [[field line-fn]]
                    (values/field-text value field number? line-fn)))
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

(defn- samples-sources
  "The source of the samples of a version, then the source of each log
  transform, to the first source that a log transform did not write.

  Custom records can name each other, thus this stops at a repeated source."
  [{:keys [data versions] :as context} reader]
  (loop [reader  reader
         visited #{}
         sources []]
    (let [source (samples-source context reader)
          record (:record (versions source))]
      (if (or (nil? source) (visited source))
        sources
        (let [sources (conj sources {:record record
                                     :value  (retained-value data source)})]
          (if (= :transform-log (values/lookup record :analysis))
            (recur (versions source) (conj visited source) sources)
            sources))))))

(defn- trace-lines
  "Lines for the allocation traces inside an entry that analyses read."
  [{:keys [data trace-paths]} id]
  (into []
        (comp (filter #(= id (first %)))
              (map (fn [path]
                     (str "allocation trace at " (values/print-complete path)
                          (when-some [line (values/field-text
                                            (values/lookup-in data path)
                                            :eval-count
                                            number?
                                            #(values/quantity % "evaluation"))]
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
                   (filter #(isa? (values/lookup-in data (conj (vec %) :type))
                                  :criterium/allocation-trace))
                   (distinct)))
       (values/sort-by-text vector)))

;;; Nodes

(defn- title
  "The first label line of a node."
  [kind identity]
  (if (= :earlier-version kind)
    (let [[id position] identity]
      (str (values/print-complete id) " (earlier version, " position
           " before the current version)"))
    (str (values/print-complete identity)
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
  (when-some [value-type (values/lookup value :type)]
    [(str "type " (values/print-bounded value-type))]))

(defn- version-node
  [{:keys [data detail summaries?] :as context} {:keys [id record] :as version}]
  (let [node-id   (:node version)
        operation (values/lookup record :analysis)
        value     (retained-value data node-id)]
    (node node-id
          (into []
                cat
                [(when (some? operation)
                   [(str "operation " (values/print-bounded operation))])
                 (unreadable-lines record)
                 (type-lines value)
                 (when (and (sample-value? value)
                            (not (source-shows-counts? context version)))
                   (sample-count-lines value))
                 (when (= [:entry id] node-id)
                   (trace-lines context id))
                 (settings/setting-lines
                  detail id record (map val (readable-inputs record)))
                 (when summaries?
                   (summaries/summary-lines
                    value (samples-sources context version)))]))))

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
     :lines [(cond-> (values/print-bounded role)
               show-path? (str " " (values/print-complete path)))]}))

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

  The options change labels only. Throws ExceptionInfo if data or
  options is not a map, or if an option or its value is unknown."
  ([data] (graph data {}))
  ([data options]
   (check-arguments data options)
   (let [entries  (shown-entries data)
         versions (into [] (mapcat entry-versions) entries)
         context  {:data        data
                   :detail      (:detail options :detailed)
                   :summaries?  (:summaries? options false)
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
     {:nodes (values/sort-by-text (juxt :kind :identity) nodes)
      :edges (values/sort-by-text (juxt :kind :from :to :role :path) edges)})))

(defn dot
  "Return the provenance graph of an analysis data map as Graphviz DOT text.

  The options are those of `graph`. This does not need Graphviz. To render
  the text, write it to a file and run `dot -Tsvg graph.dot -o graph.svg`."
  ([data] (dot data {}))
  ([data options]
   (dot-text/digraph (graph data options))))
