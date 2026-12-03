(ns advent-2026.day03
  "Foggy Forest"
  (:require
   [advent.grid :as grid]
   [advent.util :as util]))

;;; Part 1
;; Find all squares

(defn parse-grid
  "Parses the grid into {x #{y...}}"
  [input]
  (->> input
       (grid/parse (fn [[x y] ch] (when (= \# ch) {x #{y}})))
       (apply merge-with into)))

(defn find-squares [candidates-fn grid]
  (for [[x ys] grid
        y ys
        [x1 y1] (candidates-fn grid [x y])
        :let [dx (- x1 x)
              dy (- y1 y)
              pos0 [x y]
              pos1 [x1 y1]
              pos2 [(- x1 dy) (+ y1 dx)]
              pos3 [(- x dy) (+ y dx)]]
        :when (and (get-in grid pos2)
                   (get-in grid pos3))]
    [pos0 pos1 pos2 pos3]))

(defn candidates-1 [grid [x y]]
  (for [y1 (drop-while #(<= % y) (sort (get grid x)))]
    [x y1]))

(defn part1 [input]
  (count (find-squares candidates-1 (parse-grid input))))

(comment
  (time (util/run part1)))

;;; Part 2
;; Find square at any rotation

(defn candidates-2 [grid [x y]]
  (concat
   ;; Any point down and right of [x y]
   (for [x1 (drop-while #(<= % x) (sort (keys grid)))
         y1 (drop-while #(<= % y) (sort (get grid x1)))
         :when (not= [x y] [x1 y1])]
     [x1 y1])
   ;; Plus the part 1 candidates (exact squares)
   (candidates-1 grid [x y])))

(defn part2 [input]
  (count (find-squares candidates-2 (parse-grid input))))

(comment
  (time (util/run part2)))
