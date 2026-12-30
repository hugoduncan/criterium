(ns criterium.analyse.provenance
  "Attach evidence at the point where an analysis publishes a result.")

(defn assoc-result
  "Record present inputs as paths in the pre-step data map. Retain the
  previous record when an ID is reused, without retaining its sample data."
  [data id result analysis requested paths options]
  (let [inputs (into {} (filter (fn [[_ path]]
                                  (and path (get-in data path)))) paths)
        previous (get-in data [id :provenance])
        provenance (cond-> {:analysis analysis
                            :inputs inputs
                            :requested (or requested {})
                            :options options}
                     previous (assoc :previous previous))]
    (assoc data id (assoc result :provenance provenance))))

(defn assoc-metrics
  "Include the selected metric IDs, not the unfiltered request."
  [data id result analysis requested paths options]
  (assoc-result data id result analysis requested paths
                (assoc options
                       :metric-ids (vec (keys (:metrics-defs result))))))
