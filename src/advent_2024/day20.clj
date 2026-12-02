;; Template for day namespaces

(ns advent-2024.day20
  "Race Condition"
  (:require [advent.algo :as algo]
            [advent.grid :as grid]
            [advent.util :as util]))

(def example
  (util/example-input
   "###############
   #...#...#.....#
   #.#.#.#.#.###.#
   #S#...#.#.#...#
   #######.#.#.###
   #######.#.#...#
   #######.#.###.#
   ###..E#...#...#
   ###.#######.###
   #...###...#...#
   #.#####.#.###.#
   #.#...#.#.#...#
   #.#.#.#.#.#.###
   #...#...#...###
   ###############"))

;;; Part 1
;; Best routes through the max allowing 2 steps of "cheating"

(defn parse-input [input]
  (let [cells (grid/parse input)]
    {:start (ffirst (filter (comp #{\S} second) cells))
     :end (ffirst (filter (comp #{\E} second) cells))
     :grid (into {} (map (fn [[pos ch]] [pos (if (= \# ch) \# \.)])) cells)}))

(defn part1
  ([input] (part1 input 2 100))
  ([input max-cheat time-saved-threshold]
   (let [{:keys [grid start end]} (parse-input input)
         neighbors (fn [pos]
                     (for [n (grid/neighbors-4 pos)
                           :when (= \. (grid n))]
                       [1 n]))
         base-path (algo/dijkstra-path neighbors start end)
         pos->idx (into {} (map-indexed #(vector %2 %1) base-path))]
     ;; Look at all squares `max-cheat` distance away from the current one and
     ;; see how much time we save by skipping to that square.
     (count
      (for [[idx [x y]] (map-indexed vector base-path)
            dx (range (- (inc max-cheat)) (inc max-cheat))
            dy (range (- (inc (- max-cheat (abs dx)))) (inc (- max-cheat (abs dx))))
            :let [idx' (pos->idx [(+ x dx) (+ y dy)])]
            :when idx'
            :let [cheat-time (+ (abs dx) (abs dy))
                  time-saved (- idx' idx cheat-time)]
            :when (and (<= cheat-time max-cheat)
                       (<= time-saved-threshold time-saved))]
        time-saved)))))

(comment
  (time (part1 example 2 1))
  ;; => 44
  (time (util/run part1)))

;;; Part 2
;; Same, but allowing 20 steps of "cheating"

(defn part2 [input]
  (part1 input 20 100))

(comment
  (time (util/run part2)))
