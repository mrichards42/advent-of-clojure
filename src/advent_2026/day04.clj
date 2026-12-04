(ns advent-2026.day04
  "Perilous Pier"
  (:require
   [advent.util :as util]
   [clojure.string :as str]))

;;; Part 1
;; Fix the broken bar codes

(defn fill-instruction [instr segment]
  (loop [[x & xs] instr
         [y & ys] segment
         ret []]
    (cond
      (nil? x) ret                        ; out of instructions
      (nil? y) (apply conj ret x xs)      ; out of segments
      (= x y)  (recur xs ys (conj ret x)) ; exact match
      (= \? y) (recur xs ys (conj ret x)) ; segment matches anything
      (= \? x) (recur xs ys (conj ret y)) ; fill instruction
      :else nil)))                        ; no match

(defn try-print-barcode [n instr barcode]
  (if (empty? barcode)
    instr
    (when-let [instr' (fill-instruction instr (take n barcode))]
      (recur n instr' (drop n barcode)))))

(defn print-barcode
  ([barcode] (print-barcode 1 (vec barcode)))
  ([n barcode]
   (or (try-print-barcode n (take n barcode) (drop n barcode))
       (recur (inc n) barcode))))

(defn part1 [input]
  (->> (str/split-lines input)
       (map (comp count print-barcode))
       (apply +)))

(comment
  (time (util/run part1)))

;;; Part 2
;; It's actually one giant bar code

(defn part2 [input]
  (->> (str/replace input "\n" "")
       (print-barcode)
       (count)))

(comment
  (time (util/run part2)))
