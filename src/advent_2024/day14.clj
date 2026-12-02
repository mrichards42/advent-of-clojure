(ns advent-2024.day14
  "Restroom Redoubt"
  (:require [advent.util :as util]
            [clojure.string :as str]))

(def example
  (util/example-input
   "p=0,4 v=3,-3
   p=6,3 v=-1,-3
   p=10,3 v=-1,2
   p=2,0 v=2,-1
   p=0,0 v=1,3
   p=3,0 v=-2,-2
   p=7,6 v=-1,-3
   p=3,0 v=-1,-2
   p=9,3 v=2,3
   p=7,3 v=-1,2
   p=2,4 v=2,-3
   p=9,5 v=-3,-3
   "))

;;; Part 1

(defn parse-line [line]
  (let [[px py vx vy] (map parse-long (re-seq #"-?\d+" line))]
    {:pos [px py]
     :vel [vx vy]}))

(defn parse-input [input]
  (map parse-line (str/split-lines input)))

(defn move-robot [steps w h robot]
  (let [{[px py] :pos
         [vx vy] :vel} robot]
    {:pos [(mod (+ px (* vx steps)) w)
           (mod (+ py (* vy steps)) h)]
     :vel [vx vy]}))

(defn robot-count [robots [x1 x2] [y1 y2]]
  (let [g (frequencies (map :pos robots))]
    (apply +
           (for [x (range x1 (inc x2))
                 y (range y1 (inc y2))]
             (g [x y] 0)))))

#_(defn part1 [input]
    (let [robots (parse-input input)
          w 11
          h 7
          robots' (map #(move-robot 100 w h %) robots)]
      (println robots')
      (* (robot-count robots' [0 4] [0 2]) ; TL
         (robot-count robots' [6 10] [0 2]) ; TR
         (robot-count robots' [0 4] [4 6]) ; BL
         (robot-count robots' [6 10] [4 6]) ; BR
         )))
(defn part1 [input]
  (let [robots (parse-input input)
        w 101
        h 103
        robots' (map #(move-robot 100 w h %) robots)]
    (println robots')
    (* (robot-count robots' [0 49] [0 50]) ; TL
       (robot-count robots' [51 100] [0 50]) ; TR
       (robot-count robots' [0 49] [52 102]) ; BL
       (robot-count robots' [51 100] [52 102]) ; BR
       )))
(comment
  (part1 example)
  (time (util/run part1)))

;;; Part 2

(defn tree-score [robots]
  (let [g (frequencies (map :pos robots))
        tl-count (apply +
                        (for [y (range 0 30)
                              x (range 0 (- 30 y))]
                          (g [x (- 102 y)] 0)))
        tr-count (apply +
                        (for [y (range 0 30)
                              x (range 0 (- 30 y))]
                          (g [(- 100 x) (- 102 y)] 0)))]
    (+ tl-count tr-count)))

;; something like this . . . need to speed up the calculation though, it's very
;; slow
(require '[advent-2024.day12 :refer [contiguous-regions]])
(defn region-score [robots]
  (->> robots
       (map :pos)
       (into #{})
       (contiguous-regions)
       (map count)
       (apply max)))

(require '[advent.viz :as v])
(defn part2 [input]
  (let [robots (parse-input input)
        w 101
        h 103
        states (->> robots
                    (iterate (fn [rs] (mapv #(move-robot 1 w h %) rs)))
                    (take 10403)
                    (map-indexed (fn [idx state]
                                   (when (zero? (mod idx 100))
                                     (println idx))
                                   #_[(tree-score state) idx state]
                                   [(- (region-score state)) idx state]))
                    (vec)
                    #_(reduce (fn [s state]
                                (when (or (zero? (mod (count s) 100))
                                          (< 10400 (count s)))
                                  (println (count s)))
                                (if (contains? s state)
                                  (reduced s)
                                  (conj s state)))
                              #{}))
        best-states (->> states
                         (sort-by first)
                         (take 10))
        colors [:white :green :red :blue]]
    (println :states (count states))
    #_(println :best (count best-states))
    (v/run-viz
     {:buf-size 1000000}
     (doseq #_[[idx rs] states] [[score idx rs] best-states]
            (v/clear)
            (v/draw 0 0 (format "score: %d; frame: %d     " score idx))
            (doseq [[[x y] n] (frequencies (map :pos rs))]
              (v/draw-px x (+ 2 y) (nth colors n)))
            (v/refresh!)
            (Thread/sleep 1500)))
    (v/join-event-thread)))

(comment
  ;; 6355 <-- how did people do this one????
  ;; some kind of metric of clustering I assume
  (def seen (time (util/run part2)))
  (def seen (time (advent.util/run advent-2024.day14/part2))))

(defn viz [_]
  (try
    (part2 (util/data))
    (finally (v/stop!))))
