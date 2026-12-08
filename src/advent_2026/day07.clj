(ns advent-2026.day07
  "Lava Flows"
  (:require
   [advent.util :as util]
   [clojure.math.combinatorics :as combo]
   [clojure.string :as str]))

;;; Part 1
;; Find SHOVEL

(defn parse-instruction [line]
  (or (when-let [[_ node a b] (re-matches #"([A-Z]+) is between ([A-Z]+) and ([A-Z]+)" line)]
        [{:node node :between #{a b}}
         {:node a :extends [b node]}
         {:node b :extends [a node]}])
      (when-let [[_ node offset other] (re-matches #"([A-Z]+) is ([\d,+-]+) from ([A-Z]+)" line)]
        (let [offset (mapv parse-long (str/split offset #","))]
          [{:node node :offset offset :from other}
           {:node other :offset (mapv - offset) :from node}]))
      (when-let [[_ node pos] (re-matches #"([A-Z]+) is at (.*)" line)]
        [{:node node :at (mapv parse-long (str/split pos #","))}])))

(defn neighbors [{:keys [between extends from]}]
  (or between extends (some-> from vector)))

(defn distance [[x0 y0] [x1 y1]]
  [(- x1 x0) (- y1 y0)])

(defn midpoint [p0 p1]
  (mapv (fn [p d] (+ p (/ d 2))) p0 (distance p0 p1)))

(defn extend-line [p0 p1]
  (mapv + p1 (distance p0 p1)))

(defn place-node [graph {:keys [node between offset from at extends] :as edge}]
  (let [pos (cond
              at at
              offset (mapv + (get graph from) offset)
              between (apply midpoint (map graph between))
              extends (apply extend-line (map graph extends)))]
    (when-not pos
      (throw (ex-info "Unable to place node" {:graph graph :edge edge})))
    (assoc graph node pos)))

(defn place-nodes [edges]
  (loop [graph {}
         edges edges]
    (if-let [to-place (not-empty (filterv #(every? graph (neighbors %)) edges))]
      (let [graph' (reduce place-node graph to-place)
            edges' (filterv (comp not graph' :node) edges)]
        (recur graph' edges'))
      graph)))

(defn- as-graphviz [input-str graph]
  (-> input-str
      (str/replace #"(([A-Z]+) is between ([A-Z]+) and ([A-Z]+))" "$2--$3[tooltip=\"$1\"]; $2--$4[tooltip=\"$1\"];")
      (str/replace #"(([A-Z]+) is .* from ([A-Z]+))" "$2--$3 [tooltip=\"$1\"];")
      (str/replace #"([A-Z]+) is at .*" "")
      (str (str/join "\n" (map (fn [[node pos]] (format "%s [style=filled tooltip=\"%s %s\"];" node node pos)) graph)))
      (as-> $ (str "graph { X[style=filled fillcolor=green]"  $ "}"))))

(defn part1 [input]
  (let [edges (into [] (mapcat parse-instruction) (str/split-lines input))]
    (get (place-nodes edges) "SHOVEL")))

(comment
  (time (util/run part1))
  ;; graphviz
  (spit "day07.dot" (as-graphviz (util/data) nil)))

;;; Part 2
;; Find X

;; Some nodes have the same definition!
(defn find-identical [edges]
  (for [[_ group-edges] (group-by #(dissoc % :node) edges)
        :let [nodes (mapv :node group-edges)]
        [a b] (combo/permuted-combinations nodes 2)]
    {:node a :offset [0 0] :from b}))

;; Some nodes are only constrained by being the midpoints of two parallel lines
(defn find-parallel [edges]
  (for [;; 1. find all lines (:between)
        {:keys [node between]} (filterv :between edges)
        ;; 2. see if there are any common offsets for the two end points
        :let [[a b] (seq between)
              a-offsets (into {} (comp (filter #(= a (:node %))) (filter :offset) (map (juxt :offset :from))) edges)
              b-offsets (into {} (comp (filter #(= b (:node %))) (filter :offset) (map (juxt :offset :from))) edges)]
        [offset a-node] a-offsets
        :let [b-node (b-offsets offset)]
        ;; 3. if so, the midpoint of the lines must have the same shared offset
        other-mid (into [] (comp (filter #(= #{a-node b-node} (:between %))) (map :node)) edges)]
    {:node node :offset offset :from other-mid}))

(defn part2 [input]
  (let [edges (into [] (mapcat parse-instruction) (str/split-lines input))
        edges (as-> edges $
                (into $ (find-identical $))
                (into $ (find-parallel $)))
        graph (place-nodes edges)]
    #_(spit "day07.dot" (as-graphviz input graph))
    (get graph "X")))

(comment
  (time (util/run part2)))
