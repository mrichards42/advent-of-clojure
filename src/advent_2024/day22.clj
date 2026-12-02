(ns advent-2024.day22
  "Puzzle Title"
  (:require [advent.util :as util]
            [clojure.string :as str]
            ))

(def example "1\n10\n100\n2024")

;;; Part 1

(defn parse-input [input]
  (map parse-long (str/split-lines input)))

(defn monkey-rand-seq [^long seed]
  (letfn [(next-rand [^long x]
            (let [a (mod (bit-xor (* x 64) x) 16777216)
                  b (mod (bit-xor (quot a 32) a) 16777216)
                  c (mod (bit-xor (* b 2048) b) 16777216)]
              c))]
    (iterate next-rand seed)))

(defn part1 [input]
  (let [rngs (map monkey-rand-seq (parse-input input))]
    (apply + (map #(nth % 2000) rngs))))

(comment
  (part1 "1\n10\n100\n2024")
  ;; => 37327623
  (time (util/run part1)))

;;; Part 2

(defn monkey-price-seq [^long seed]
  (map #(mod % 10) (monkey-rand-seq seed)))

;; TODO: this is very slow (20 seconds)
(defn part2 [input]
  (let [price-lists (for [seed (parse-input input)
                          :let [prices (take 2001 (monkey-price-seq seed))]]
                      (map (fn [curr prev] [(- curr prev) curr])
                           (rest prices)
                           prices))
        price-sequences (for [prices price-lists]
                          (into {}
                                (reverse
                                 (map (fn [[a] [b] [c] [d price]] [[a b c d] price])
                                      prices
                                      (drop 1 prices)
                                      (drop 2 prices)
                                      (drop 3 prices)))))
        possible-sequences (set (mapcat keys price-sequences))
        best-sequence (map (fn [s]
                             [s (apply + (map (fn [prices] (prices s 0)) price-sequences))])
                           possible-sequences)]
    (second (apply max-key second best-sequence))))

(comment

  (part2 "1\n2\n3\n2024")
  ;; => 23
  (time (util/run part2)))
