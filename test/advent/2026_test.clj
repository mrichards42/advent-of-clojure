(ns advent.2026-test
  (:require [clojure.test :refer :all]
            [advent.util :as util]
            [advent-2026.day01 :as day01]
            [advent-2026.day02 :as day02]
            [advent-2026.day03 :as day03]
            [advent-2026.day04 :as day04]
            [advent-2026.day05 :as day05]
            [advent-2026.day06 :as day06]
            [advent-2026.day07 :as day07]
            [advent-2026.day08 :as day08]
            #_[advent-2026.day09 :as day09]
            #_[advent-2026.day10 :as day10]
            #_[advent-2026.day11 :as day11]
            #_[advent-2026.day12 :as day12]))

(deftest day01-test
  (is (= 165807936 (util/run day01/part1)))
  (is (= 302342992 (util/run day01/part2))))

(deftest day02-test
  (is (= 3585 (util/run day02/part1)))
  (is (= 5977 (util/run day02/part2))))

(deftest day03-test
  (is (= 281 (util/run day03/part1)))
  (is (= 944 (util/run day03/part2))))

(deftest day04-test
  (is (= 7874 (util/run day04/part1)))
  (is (= 1772 (util/run day04/part2))))

(deftest day05-test
  (is (= 24948 (util/run day05/part1)))
  (is (= 37933554 (util/run day05/part2))))

(deftest day06-test
  (is (= 1352 (util/run day06/part1)))
  (is (= [34 55] (util/run day06/part2))))

(deftest day07-test
  (is (= [14381 17240] (util/run day07/part1)))
  (is (= [13215 14202] (util/run day07/part2))))

(deftest day08-test
  (is (= "kqrbhfpvqrpfkqrb" (util/run day08/part1)))
  (is (= "bhffprqvpbhqkfqv" (util/run day08/part2))))
