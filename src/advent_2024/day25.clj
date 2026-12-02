(ns advent-2024.day25
  "Code Chronicle"
  (:require [advent.util :as util]
            [clojure.string :as str]))

;;; Part 1

(defn parse-input [input]
  (for [block (str/split input #"\n\n")]
      {:kind (if (str/starts-with? block "#") :lock :key)
       :heights (vec
                 (for [col (apply map vector (str/split-lines block))]
                   (dec (count (filter #{\#} col)))))}))

(defn part1 [input]
  (let [grouped (group-by :kind (parse-input input))]
    (count
     (for [{k :heights} (:key grouped)
           {lock :heights} (:lock grouped)
           :when (every? #(< % 6) (map + k lock))]
       [k lock]))))

(comment
  (time (util/run part1)))
