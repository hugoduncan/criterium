(ns criterium.analysis-graph.dot-text
  "Write the model of an analysis graph as Graphviz DOT text."
  (:require
   [clojure.string :as str]))

(defn- label
  "A quoted label that shows each line as it is."
  [lines]
  (let [escaped #(-> %
                     ;; Readable text can have a line break, as in a keyword.
                     (str/replace "\n" "\\n")
                     (str/replace "\r" "\\r")
                     ;; Graphviz decodes HTML entities in a quoted string.
                     (str/replace "&" "&amp;")
                     (str/replace "\\" "\\\\")
                     (str/replace "\"" "\\\""))]
    (str "\"" (str/join (map #(str (escaped %) "\\l") lines)) "\"")))

(defn- style
  "The line style of a node or edge. The label has the same meaning in words."
  [kind]
  (case kind
    (:earlier-version :replaced-by)          "dashed"
    (:missing-source :unrecorded-value
                     :version-not-recorded
                     :possible-version)      "dotted"
    "solid"))

(defn- attributes
  [{:keys [kind lines]}]
  (str "[label=" (label lines) ", style=" (style kind) "]"))

(defn digraph
  "The DOT text of a graph model.

  Node names are generated in the order of the nodes, thus no data can
  change the syntax."
  [{:keys [nodes edges]}]
  (let [names (into {}
                    (map-indexed (fn [i {:keys [kind identity]}]
                                   [[kind identity] (str "n" i)]))
                    nodes)
        statements
        (concat
         ["node [shape=box]"]
         (map (fn [{:keys [kind identity] :as node}]
                (str (names [kind identity]) " " (attributes node)))
              nodes)
         (map (fn [{:keys [from to] :as edge}]
                (str (names from) " -> " (names to) " " (attributes edge)))
              edges))]
    (str "digraph {\n"
         (str/join (map #(str "  " % ";\n") statements))
         "}\n")))
