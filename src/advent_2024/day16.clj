(ns advent-2024.day16
  "Reindeer Maze"
  (:require [advent.algo :as algo]
            [advent.grid :as grid]
            [advent.util :as util]))

;;; Part 1

(defn parse-input [input]
  (let [cells (grid/parse input)
        start (first (filter (comp #{\S} second) cells))
        end (first (filter (comp #{\E} second) cells))]
    {:grid (into {} (map (juxt first (comp #(if (= \# %) % \.) second)) cells))
     :start (first start)
     :end (first end)}))

(def moves
  {\> [1 0]
   \< [-1 0]
   \v [0 1]
   \^ [0 -1]})

(def turns
  {\> [\^ \v]
   \< [\v \^]
   \v [\< \>]
   \^ [\> \<]})

(defn empty-space? [grid pos]
  (= \. (grid pos)))

(defn can-move? [grid pos dir]
  (empty-space? grid (map + pos (moves dir))))

(defn neighbors [grid [pos dir]]
  (let [forward (mapv + pos (moves dir))
        left (get-in turns [dir 0])
        right (get-in turns [dir 1])]
    (filter identity
            [(when (empty-space? grid forward) [1 [forward dir]])
             (when (can-move? grid pos left) [1000 [pos left]])
             (when (can-move? grid pos right) [1000 [pos right]])])))

(defn part1 [input]
  (let [{:keys [grid start end]} (parse-input input)
        ends (set (map #(vector end %) (keys moves)))
        dists (algo/dijkstra (partial neighbors grid) #{[start \>]} ends)]
    (first (keep dists ends))))

(comment
  (time (util/run part1)))

;;; Part 2

(def flip-dir
  {\> \<
   \< \>
   \v \^
   \^ \v})

(defn part2 [input]
  (let [{:keys [grid start end]} (parse-input input)
        ;; forward traversal
        ends (set (map #(vector end %) (keys moves)))
        dists (algo/dijkstra (partial neighbors grid) #{[start \>]} ends)
        target-dist (first (keep dists ends))
        ;; backward traversal
        rneighbors (fn [[pos dir]]
                     (map #(update-in % [1 1] flip-dir)
                          (neighbors grid [pos (flip-dir dir)])))
        rend #{[start \>]}
        rstart (filter dists ends)
        rdists (algo/dijkstra rneighbors rstart rend)]
    ;; now see which nodes are part of a shortest path
    (->> (for [node (keys dists)
               :when (rdists node)
               :let [total (+ (dists node) (rdists node))
                     pos (first node)]
               :when (<= total target-dist)]
           pos)
         (set)
         (count))))

(comment
  (time (util/run part2)))

(require '[advent.viz :as v])
(defn viz [{:keys [input delay-ms]}]
  (let [{:keys [grid start end]} (parse-input (or input (util/data)))
        ;; forward traversal
        ends (set (map #(vector end %) (keys moves)))
        dists (algo/dijkstra (partial neighbors grid) #{[start \>]} ends)
        target-dist (first (keep dists ends))
        ;; backward traversal
        rneighbors (fn [[pos dir]]
                     (map #(update-in % [1 1] flip-dir)
                          (neighbors grid [pos (flip-dir dir)])))
        rend #{[start \>]}
        rstart (filter dists ends)
        rdists (algo/dijkstra rneighbors rstart rend)
        ;; nodes that are part of the shortest path, in the order we want to
        ;; draw them
        shortest-path-nodes (->> (for [node (keys dists)
                                       :when (rdists node)
                                       :let [total (+ (dists node) (rdists node))
                                             pos (first node)]
                                       :when (<= total target-dist)]
                                   [(min (rdists node) (dists node))
                                    pos])
                                 (sort-by first)
                                 (map second)
                                 (distinct))]
    ;; draw!
    (v/run-viz
     {:buf-size 0}
     (doseq [[[x y] ch] grid]
       (v/draw-px x y (if (= \. ch) "#888888" "#333333")))
     (doseq [[x y] shortest-path-nodes]
       (v/draw-px x y :green)
       (when delay-ms
         (Thread/sleep delay-ms))
       (v/refresh!))
     (v/draw 150 35 (format "Total tiles: %d" (count shortest-path-nodes))))))
