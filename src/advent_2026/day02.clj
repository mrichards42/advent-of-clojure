(ns advent-2026.day02
  "Fulminating Farmland"
  (:require
   [advent.util :as util]))

;;; Part 1
;; How far do you travel with the input program

(def color->idx
  (zipmap "roygbv" (range)))

(defn step [pos next-pos]
  (inc (mod (dec (- next-pos pos)) 6)))

(comment
  ;; checking the `step` calculation
  (= (map #(repeat 6 %) [6 1 2 3 4 5])
     (for [gap (range 6)]
       (map step (range 6) (drop gap (cycle (range 6)))))))

(defn part1 [input]
  (reduce (fn [pos next-pos]
            (+ pos (step pos next-pos)))
          (color->idx \r)
          (map color->idx input)))

(comment
  (time (util/run part1)))

;;; Part 2
;; How far _could_ you travel if you rearranged the program

(defn best-step [pos available]
  (->> available
       (sort-by #(step pos (key %)) #(compare %2 %1))
       (drop-while (comp zero? val))
       (ffirst)))

(defn part2 [input]
  (loop [pos (color->idx \r)
         available (frequencies (map color->idx input))]
    (if-some [next-step (best-step pos available)]
      (recur (+ pos (step pos next-step))
             (update available next-step dec))
      pos)))

(comment
  (time (util/run part2)))
