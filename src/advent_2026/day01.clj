;; Template for day namespaces

(ns advent-2026.day01
  "Dusty Shed"
  (:require
   [advent.util :as util]
   [clojure.string :as str]))

;;; Part 1
;; Product of the 3 most common ids

(defn part1 [input]
  (->> (str/split-lines input)
       (map parse-long)
       (frequencies)
       (sort-by second #(compare %2 %1))
       (take 3)
       (map first)
       (apply *)))

(comment
  (time (util/run part1)))

;;; Part 2
;; Product of the 3 least common ids

(defn part2 [input]
  (->> (str/split-lines input)
       (map parse-long)
       (frequencies)
       (sort-by second)
       (take 3)
       (map first)
       (apply *)))

(comment
  (time (util/run part2)))
