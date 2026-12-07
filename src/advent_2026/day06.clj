(ns advent-2026.day06
  "Rhythmic Factory"
  (:require
   [advent.matrix :as m]
   [advent.util :as util]
   [clojure.string :as str]))

;;; Part 1
;; What's in the middle of the grid?

(defn parse [input]
  (apply merge-with into
         (for [line (str/split-lines input)
               :let [[light & others] (mapv parse-long (re-seq #"\d+" line))]
               other others]
           {light #{other}
            other #{light}})))

(defn place-light [grid constraints]
  (case (count constraints)
    ;; place next to these two
    2 (let [[[x1 y1] [x2 y2]] constraints] [(max x1 x2) (max y1 y2)])
    ;; place where there isn't already a light
    1 (let [[[x y]] constraints] (first (remove grid [[(inc x) y] [x (inc y)]])))))

(defn place-lights* [grid lights frontier]
  (->> (remove grid frontier)
       ;; [id neighbors-already-in-the-grid]
       (mapv (fn [id] [id (keep grid (get lights id))]))
       ;; sort by most constrained
       (sort-by (comp - count second))
       (reduce (fn [grid [id constraints]]
                 (let [pos (place-light grid constraints)]
                   (-> grid (assoc id pos) (assoc pos id))))
               grid)))

;; algorithm:
;; 1. start at the top left corner (arbitrary corner since you can rotate)
;; 2. place two neighbors
;; 3. repeat -- now the frontier is effectively corner pieces since we
;; eliminated the top and left edges
(defn place-lights [lights]
  (let [corner (some (fn [[id neighbors]] (when (= 2 (count neighbors)) id)) lights)]
    (loop [grid {corner [0 0]}
           frontier (set (get lights corner))]
      (if (seq frontier)
        (recur (place-lights* grid lights frontier)
               (set (remove grid (mapcat lights frontier))))
        grid))))

(defn part1 [input]
  (let [grid (into {} (filter (comp number? val)) (place-lights (parse input)))
        [x-max y-max] (last (sort (keys grid)))]
    (assert (and (even? x-max) (even? y-max)))
    (get grid [(/ x-max 2) (/ y-max 2)])))

(comment
  (time (util/run part1))
  ;; as graphviz
  (str "graph {" (str/replace (util/data) #"(\d+)-([\d,]+)" "$1--{$2};") "}"))

;;; Part 2
;; Figure out a transformation of the grid and find light #2026

(defn transform-matrix
  "Figure out the affine transform necessary to get from `starts` to `ends`."
  [starts ends]
  (let [trans* (m/invert (m/translate (first starts)))
        [i* j*] (mapv #(m/transform trans* %) (rest starts))
        trans' (m/invert (m/translate (first ends)))
        [i' j'] (mapv #(m/transform trans' %) (rest ends))
        transforms [;; translate to 0 0
                    trans*
                    ;; transform to basis vectors
                    (m/invert (m/change-basis i* j*))
                    ;; change basis to goal
                    (m/change-basis i' j')
                    ;; translate to goal
                    (m/invert trans')]]
    (apply m/prod (reverse transforms))))

;; I did this by hand originally, then came back and did all the matrix math
(defn part2 [input]
  (let [grid (into {} (filter (comp number? key)) (place-lights (parse input)))
        goal [[47 30] [29 59] [56 35]]
        actual (map grid [1 2 3])
        affine-transform (transform-matrix actual goal)]
    (m/transform affine-transform (get grid 2026))))

(comment
  (time (util/run part2)))
