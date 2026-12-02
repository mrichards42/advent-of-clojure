;; Template for day namespaces

(ns advent-2024.day15
  "Puzzle Title"
  (:require [advent.grid :as grid]
            [advent.util :as util]
            [clojure.string :as str]))

(def example
  (util/example-input
   "##########
   #..O..O.O#
   #......O.#
   #.OO..O.O#
   #..O@..O.#
   #O#..O...#
   #O..O..O.#
   #.OO.O.OO#
   #....O...#
   ##########

   <vv>^<v^>v>^vv^v>v<>v^v<v<^vv<<<^><<><>>v<vvv<>^v^>^<<<><<v<<<v^vv^v>^
   vvv<<^>^v^^><<>>><>^<<><^vv^^<>vvv<>><^^v>^>vv<>v<<<<v<^v>^<^^>>>^<v<v
   ><>vv>v^v^<>><>>>><^^>vv>v<^^^>>v^v^<^^>v^^>v^<^v>v<>>v^v^<v>v^^<^^vv<
   <<v<^>>^^^^>>>v^<>vvv^><v<<<>^^^vv^<vvv>^>v<^^^^v<>^>vvvv><>>v^<<^^^^^
   ^><^><>>><>^^<<^^v>>><^<v>^<vv>>v>>>^v><>^v><<<<v>>v<v<v>vvv>^<><<>^><
   ^>><>^v<><^vvv<^^<><v<<<<<><^v<<<><<<^^<v<^^^><^>>^<v^><<<^>>^v<v^v<v^
   >^>>^v>vv>^<<^v<>><<><<v<<v><>v<^vv<<<>^^v^>^^>>><<^v>>v^v><^^>>^<>vv^
   <><^^>^^^<><vvvvv^v<v<<>^v<v>v<<^><<><<><<<^^<<<^<<>><<><^^^>^^<>^>v<>
   ^^>vv<^v^v<vv>^<><v<^v>^^^>>>^^vvv^>vvv<>>>^<^>>>>>^<<^v>^vvv<>^<><<v>
   v^^>>><<^^<>>^v^<v^vv<>v^<<>^<^v^v><^<<<><<^<v><v<>vv>>v><v^<vv<>v^<<^
   "))

;;; Part 1

(defn parse-input [input]
  (let [[grid-in moves-in] (str/split input #"\n\n")
        cells (grid/parse grid-in)]
    {:grid (into {} cells)
     :robot (ffirst (filter (comp #{\@} second) cells))
     :moves (keep {\> [1 0]
                   \< [-1 0]
                   \v [0 1]
                   \^ [0 -1]}
                  moves-in)}))

(defn boxes-in-line [grid robot move]
  (->> (iterate (partial mapv + move) robot)
       (take-while (comp #{\O} grid))
       (vec)))

(defn step [[grid robot] move]
  (let [robot' (mapv + move robot)]
    (case (grid robot')
      \# [grid robot] ; no change
      \. [(-> grid
              (assoc robot \.)
              (assoc robot' \@))
          robot']
      \O (let [boxes (boxes-in-line grid robot' move)
               last-box (peek boxes)
               next-space (mapv + move last-box)]
           (if (= \# (grid next-space))
             [grid robot] ; hit a wall
             [(-> grid
                  (assoc robot \.)
                  (assoc robot' \@)
                  (assoc next-space \O))
              robot'])))))

(defn part1 [input]
  (let [{:keys [grid robot moves]} (parse-input input)]
    (->> (reduce step [grid robot] moves)
         (first)
         (filter (comp #{\O} val))
         (map (fn [[[x y]]] (+ x (* 100 y))))
         (apply +))))

(comment
  (time (util/run part1)))

;;; Part 2

(defn parse-input-2 [input]
  (let [[grid-in moves-in] (str/split input #"\n\n")
        cells (apply concat (grid/parse (fn [[x y] ch]
                                          (case ch
                                            \@ [[[(* 2 x) y] \@]
                                                [[(inc (* 2 x)) y] \.]]
                                            \O [[[(* 2 x) y] \[]
                                                [[(inc (* 2 x)) y] \]]]
                                            [[[(* 2 x) y] ch]
                                             [[(inc (* 2 x)) y] ch]]))
                                        grid-in))]
    {:grid (into {} cells)
     :robot (ffirst (filter (comp #{\@} second) cells))
     :moves (keep {\> [1 0]
                   \< [-1 0]
                   \v [0 1]
                   \^ [0 -1]}
                  moves-in)}))

(defn move-boxes-2
  ([grid box-cells move] (move-boxes-2 grid (set box-cells) box-cells move))
  ([grid to-move frontier move]
   (if (seq frontier)
     (let [neighbors (->> (map (partial mapv + move) frontier)
                          (mapcat (fn [pos]
                                    (case [(grid pos) move]
                                      ([\[ [0 1]] [\[ [0 -1]]) [pos (mapv + [1 0] pos)]
                                      ([\] [0 1]] [\] [0 -1]]) [pos (mapv + [-1 0] pos)]
                                      [pos])))
                          (set))
           box-neighbors (filter (comp #{\[ \]} grid) neighbors)]
       #_(println box-neighbors)
       (when-not (some (comp #{\#} grid) neighbors)
         (recur grid (into to-move box-neighbors) box-neighbors move)))
     (let [grid' (reduce (fn [g pos] (assoc g pos \.)) grid to-move)]
       (reduce (fn [g pos]
                 (assoc g (mapv + move pos)
                        (grid pos)))
               grid'
               to-move)))))

(defn step-2 [[grid robot] move]
  #_(println (grid/draw-map grid identity))
  #_(println move)
  (let [robot' (mapv + move robot)]
    (case (grid robot')
      \# [grid robot] ; no change
      (\@ \.) [(-> grid
              (assoc robot \.)
              (assoc robot' \@))
          robot']
      \[ (if-let [grid' (move-boxes-2 grid [robot' (mapv + [1 0] robot')] move)]
           [(-> grid'
                (assoc robot \.)
                (assoc robot' \@))
            robot']
           [grid robot])
      \] (if-let [grid' (move-boxes-2 grid [robot' (mapv + [-1 0] robot')] move)]
           [(-> grid'
                (assoc robot \.)
                (assoc robot' \@))
            robot']
           [grid robot]))))

(defn part2 [input]
  (let [{:keys [grid robot moves]} (parse-input-2 input)]
    (->> (reduce step-2 [grid robot] moves)
         (first)
         (filter (comp #{\[} val))
         (map (fn [[[x y]]] (+ x (* 100 y))))
         (apply +))))

(comment
    (part2 example 50000)
  (part2 example)
  (time (util/run part2)))
