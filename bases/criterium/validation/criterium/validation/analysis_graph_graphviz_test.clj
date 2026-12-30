(ns criterium.validation.analysis-graph-graphviz-test
  "Check that Graphviz keeps the nodes, edges and labels of an analysis graph.

  The test needs the Graphviz program `dot` on the path, and fails without
  it."
  (:require
   [clojure.java.shell :as shell]
   [clojure.string :as str]
   [clojure.test :refer [deftest is testing]]
   [clojure.xml :as xml]
   [criterium.analysis-graph :as analysis-graph])
  (:import
   [java.io ByteArrayInputStream IOException]
   [javax.xml.parsers SAXParserFactory]))

;;; Graphviz

(defn- render
  "The SVG text that Graphviz makes from DOT text."
  [text]
  (let [{:keys [exit out err]}
        (try
          (shell/sh "dot" "-Tsvg" :in text :in-enc "UTF-8" :out-enc "UTF-8")
          (catch IOException e
            (throw (ex-info
                    (str "Cannot run the Graphviz program `dot`. Install "
                         "Graphviz and put `dot` on the path.")
                    {:program "dot"}
                    e))))]
    (is (= [0 ""] [exit err]) "Graphviz accepts the text")
    out))

(defn- parse-svg
  "The XML elements of SVG text. This does not load the external DTD."
  [text]
  (let [parser (-> (doto (SAXParserFactory/newInstance)
                     (.setFeature
                      (str "http://apache.org/xml/features/nonvalidating/"
                           "load-external-dtd")
                      false))
                   (.newSAXParser))]
    (xml/parse (ByteArrayInputStream. (.getBytes ^String text "UTF-8"))
               (fn [source handler]
                 (.parse parser
                         ^java.io.InputStream source
                         ^org.xml.sax.helpers.DefaultHandler handler)))))

(defn- texts
  "The text of each element inside parent that has this tag."
  [parent tag]
  (->> (xml-seq parent)
       (filter #(= tag (:tag %)))
       ;; Graphviz writes a repeated space as U+00A0.
       (mapv #(str/replace (apply str (:content %)) "\u00a0" " "))))

(defn- drawn
  "The [title lines] pairs of the elements with this SVG class."
  [svg svg-class]
  (->> (xml-seq svg)
       (filter #(= svg-class (get-in % [:attrs :class])))
       (mapv (fn [element]
               [(first (texts element :title)) (texts element :text)]))))

;;; Model

(defn- visible-lines
  "Label lines in which a line break is visible text."
  [lines]
  (mapv #(-> %
             (str/replace "\n" "\\n")
             (str/replace "\r" "\\r"))
        lines))

(defn- expected-drawing
  "The nodes and edges that Graphviz must draw for a graph model."
  [{:keys [nodes edges]}]
  (let [names (into {}
                    (map-indexed (fn [i {:keys [kind identity]}]
                                   [[kind identity] (str "n" i)]))
                    nodes)]
    {:nodes (frequencies
             (map (fn [{:keys [kind identity lines]}]
                    [(names [kind identity]) (visible-lines lines)])
                  nodes))
     :edges (frequencies
             (map (fn [{:keys [from to lines]}]
                    [(str (names from) "->" (names to))
                     (visible-lines lines)])
                  edges))}))

(defn- drawing
  "The nodes and edges that Graphviz drew."
  [data options]
  (let [svg (parse-svg (render (analysis-graph/dot data options)))]
    {:nodes (frequencies (drawn svg "node"))
     :edges (frequencies (drawn svg "edge"))}))

;;; Data

(def ^:private special-characters
  "A data map whose IDs, roles, paths and options have special characters."
  (let [names  ["quote \" and backslash \\"
                (keyword "\\N")
                (keyword "a\nb")
                (keyword "a\rb")
                (keyword "<b>")
                (keyword "{a|b}")
                (keyword "&lt;")
                (keyword "a&b")
                "two  spaces"]
        record {:analysis (keyword "<i>&amp;</i>")
                :inputs   (into {} (map (juxt identity vector)) names)
                :options  (zipmap names names)}]
    (into {:reader {:provenance
                    {:inputs {:trace (into [:outside] names)}}}}
          (map (fn [id] [id {:provenance record}]))
          names)))

(def ^:private all-kinds
  "Hand-written records that give each kind of node and edge."
  (let [reading (fn [& paths]
                  {:analysis :custom
                   :inputs   (into {}
                                   (map (fn [path] [(peek path) path]))
                                   paths)})]
    {:samples  {:type        :criterium/metrics-samples
                :num-samples 100
                :batch-size  64}
     :capture  {:trace {:type       :criterium/allocation-trace
                        :eval-count 1500}}
     :x        {:provenance (assoc (reading [:x] [:samples])
                                   :previous (reading [:x]))}
     :reader   {:provenance (reading [:x] [:capture :trace] [:removed])}
     :outliers {:type       :criterium/outliers
                :outliers   {:elapsed-time {:outlier-counts {:high-mild 1}}}
                :provenance (assoc (reading [:samples])
                                   :requested {:outlier-method :medcouple}
                                   :options   {:outlier-method :tukey
                                               :alpha          0.05})}}))

(deftest graphviz-test
  ;; Graphviz is the consumer of the text. It must draw each node and edge of
  ;; the model, with the same labels.
  (testing "Graphviz draws the graph model"
    (testing "for an empty graph"
      (is (= {:nodes {} :edges {}} (drawing {} {}))))
    (testing "for names with special characters"
      (is (= (expected-drawing (analysis-graph/graph special-characters))
             (drawing special-characters {}))))
    (testing "for each kind of node and edge"
      (let [{:keys [nodes edges]} (analysis-graph/graph all-kinds)]
        (is (= #{:entry :earlier-version :path-source :missing-source
                 :unrecorded-value :version-not-recorded}
               (set (map :kind nodes))))
        (is (= #{:input :replaced-by :possible-version}
               (set (map :kind edges)))))
      (doseq [detail     [:detailed :differences]
              summaries? [false true]
              :let       [options {:detail detail :summaries? summaries?}]]
        (testing (pr-str options)
          (is (= (expected-drawing (analysis-graph/graph all-kinds options))
                 (drawing all-kinds options))))))))
