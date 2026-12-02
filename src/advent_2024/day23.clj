(ns advent-2024.day23
  "LAN Party"
  (:require [advent.util :as util]
            [clojure.set :as set]
            [clojure.string :as str]
            ))

(def example
  (util/example-input
   "kh-tc
   qp-kh
   de-cg
   ka-co
   yn-aq
   qp-ub
   cg-tb
   vc-aq
   tb-ka
   wh-tc
   yn-cg
   kh-ub
   ta-co
   de-co
   tc-td
   tb-wq
   wh-td
   ta-ka
   td-qp
   aq-cg
   wq-ub
   ub-vc
   de-ta
   wq-aq
   wq-vc
   wh-yn
   ka-de
   kh-ta
   co-tc
   wh-qp
   tb-vc
   td-yn"))

;;; Part 1

(defn parse-input [input]
  (->> (str/split-lines input)
       (map (fn [line]
              (let [[a b] (str/split line #"-")]
                {a #{b} b #{a}})))
       (apply merge-with into)))

(defn part1 [input]
  (let [edges (parse-input input)
        possible-historians (filter #(str/starts-with? % "t") (keys edges))]
    (count
     (set
      (for [computer possible-historians
            link (edges computer)
            link2 (edges link)
            :when (contains? (edges computer) link2)]
        #{computer link link2})))))

(comment
  (part1 example)
  (time (util/run part1)))

;;; Part 2

(defn find-lan-party [edges party]
  (let [neighbors (set/difference (apply set/intersection (map edges party))
                                  party)]
    (if (seq neighbors)
      (recur edges (conj party (first neighbors)))
      party)))

(defn part2 [input]
  (let [edges (parse-input input)]
    (->> (for [start (keys edges)
               other (edges start)]
           (find-lan-party edges #{start other}))
         (apply max-key count)
         (sort)
         (str/join ","))))

(comment
  (part2 example)
  (let [edges (parse-input example)]
    [(edges "wh")
    (edges "td")
    (find-lan-party edges #{"wh" "td"})]
    #_(find-lan-party edges #{"wh" "td"})
    )
  (time (util/run part2)))
