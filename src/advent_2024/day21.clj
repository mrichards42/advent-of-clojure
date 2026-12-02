(ns advent-2024.day21
  "Keypad Conundrum"
  (:require [advent.algo :as algo]
            [advent.grid :as grid]
            [advent.util :as util]
            [clojure.math :as math]
            [clojure.set :as set]
            [clojure.string :as str]))

;; TODO: there are only about 275 possible states you could be in at any point
;; in time (* 11 5 5), so it's really a matter of figuring out how those
;; translate into pushing the right buttons.

;; Maybe the trick is figuring out the most efficient transition between every
;; state? (275 * 275 = ~75000 possible transitions) and then you can use that
;; to determine positions where it is possible to press a numeric button.

;;; Part 1

(def numpad
  (into {}
        (remove (comp #{\space} second))
        (grid/parse "789\n456\n123\n 0A")))

(def arrowpad
  (into {}
        (remove (comp #{\space} second))
        (grid/parse " ^A\n<v>")))

(defn new-state [keypads]
  {:keypads keypads
   :positions (mapv #(ffirst (filter (comp #{\A} second) %)) keypads)
   #_#_:presses []
   #_#_:code []})

(defn push-key
  #_([state k] (push-key state #_(update state :presses conj k) (dec (count (:positions state))) k))
  ([state k] (push-key (vary-meta state update :presses (fnil conj []) k) (dec (count (:positions state))) k))
  ([state idx k]
   #_(println 'push-key idx k (select-keys state [:positions :presses]))
   (let [keypad (get-in state [:keypads idx])
         pos (get-in state [:positions idx])]
     (if (and (= \A k) (pos? idx))
       ;; push the button = recurse
       (recur state (dec idx) (keypad pos))
       ;; move the last robot
       (cond-> state
         (not= \A k) (update-in [:positions idx] grid/move (grid/moves-4 k))
         #_#_(zero? idx) (update :code conj (keypad pos)))))))

(defn valid-state? [state]
  (every? identity (map get (:keypads state) (:positions state))))

(defn explore-state [state]
  (letfn [(neighbors [state]
            (for [k [\> \< \^ \v \A]
                  :let [state' (push-key state k)]
                  :when (valid-state? state')]
              state'))]
    (algo/bfs neighbors #{state} (constantly false))))

(defonce steps-between
  (memoize
   (fn [arrowpad-count]
     (let [init (new-state (into [numpad] (repeat arrowpad-count arrowpad)))
           goal-states (into {} (map (fn [[pos ch]] [ch (assoc-in init [:positions 0] pos)])) numpad)]
       (reduce (fn [m [ks v]] (assoc-in m ks v))
               {}
               (for [[ch state] goal-states
                     :let [explored (explore-state state)]
                     [other-ch other-state] (dissoc goal-states ch)]
                 (let [[state steps] (first (filter (comp #{(:positions other-state)} :positions key) explored))]
                   [[ch other-ch] (:presses (meta state))])))))))

(defn code-cost [code arrowpad-count]
  (let [steps (steps-between arrowpad-count)]
    (apply +
           ;; presses
           (count code)
           ;; moving between states
           (map (fn [a b] (count (get-in steps [a b]))) (cons \A code) code))))

(defn code-presses [code arrowpad-count]
  (let [steps (steps-between arrowpad-count)]
    (apply str (mapcat (fn [a b] (conj (get-in steps [a b]) \A)) (cons \A code) code))))

(defn interpret-presses [keypad input-presses]
  (let [init-pos (ffirst (filter (comp #{\A} second) keypad))]
    (second
      (reduce (fn [[pos presses] k]
                (if (= \A k)
                  [pos (conj presses (keypad pos))]
                  [(grid/move pos (grid/moves-4 k)) presses]))
              [init-pos []]
              input-presses))))

(defn part1 [input]
  (->> (for [code (str/split-lines input)]
         (let [n (parse-long (re-find #"\d+" code))
               cost (code-cost code 2)]
           (* n cost)))
       (apply +)))

(comment
  (part1 "029A\n980A\n179A\n456A\n379A")
  (= (count (code-presses "029A" 5))
     (count (apply str (move-seq "029A" 5))))
  ;; likely correct (?)
  (->> (steps-between 6)
       (vals)
       (mapcat vals)
       (map #(conj % \A))
       (mapcat #(partition-after #{\A} %))
       (map (partial apply str))
       (set)
       (sort))
  ;; likely incorrect
  (count (move-seq (first (str/split-lines (util/data))) 5))
  (count (apply str (interpret-presses arrowpad (move-seq (first (str/split-lines (util/data))) 5))))
  (->> (mapcat #(move-seq % 5) (str/split-lines (util/data)))
       (partition-after #{\A})
       (map (partial apply str))
       (set)
       (sort))

  ; <^  vs  ^<  (1)
  ; <v  vs  v<  (1+1+2)  v<< is the exception, <v is the rule?
  ; >^  vs  ^>  (1+2)    >>^ is the exception, ^> is the rule
  ; >v  vs  v>  (2)

  ; <^  vs  ^<  (1)
  ; <v  vs  v<  (1+2)
  ; >^  vs  ^>  (1)
  ; >v  vs  v>  (1)

  (->> (apply str (interpret-presses arrowpad (code-presses (first (str/split-lines (util/data))) 5)))
       (partition-after #{\A})
       (map (partial apply str))
       (frequencies)
       (sort))
  ; (["<A" 14]
  ;  ["<^A" 7]
  ;  ["<vA" 13]    <--
  ;  [">>^A" 12]
  ;  [">A" 23]
  ;  [">^A" 5]
  ;  ["A" 25]
  ;  ["^>A" 14]
  ;  ["^A" 17]
  ;  ["v<<A" 18]   <--
  ;  ["v>A" 4]
  ;  ["vA" 20])

  (->> (apply str (interpret-presses arrowpad (move-seq (first (str/split-lines (util/data))) 5)))
       (partition-after #{\A})
       (map (partial apply str))
       (frequencies)
       (sort))
  ; (["<A" 16]
  ;  ["<^A" 7]
  ;  ["<vA" 13]
  ;  [">>^A" 14]
  ;  [">A" 25]
  ;  [">^A" 3]
  ;  ["A" 25]
  ;  ["^>A" 12]
  ;  ["^A" 17]
  ;  ["v<<A" 18]
  ;  ["v>A" 4]
  ;  ["vA" 18])

  ;; likely correct?
  (count (code-presses (first (str/split-lines (util/data))) 5))
  (count (apply str (interpret-presses arrowpad (code-presses (first (str/split-lines (util/data))) 5))))

  (->> (mapcat #(code-presses % 5) (str/split-lines (util/data)))
       (partition-after #{\A})
       (map (partial apply str))
       (set)
       (sort))

  ; => 126384
  (time (util/run part1))
  ; => 197560
  )

;;; Part 2

(def arrowpad->pos (set/map-invert arrowpad))
(def numpad->pos (set/map-invert numpad))

(defn best-path [keypad start end]
  ;; In order to move around you need to move one keypad to an arrow key, and
  ;; then mash the A button on all the previous keypads to keep moving in that
  ;; direction. So the shortest path is always going to minimize the number of
  ;; direction changes (i.e. >>>vv or vv>>> is better than >v>v>v). You also
  ;; have to avoid the "hole" in each keypad.
  (let [[x1 y1] start
        [x2 y2] end
        dx (- x2 x1)
        dy (- y2 y1)
        x-moves (repeat (abs dx) (if (pos? dx) \> \<))
        y-moves (repeat (abs dy) (if (pos? dy) \v \^))
        hits-corner? (fn [moves]
                       (let [final-pos (reduce grid/move start (map grid/moves-4 moves))]
                         (not (keypad final-pos))))]
    (vec
     (cond
       ;; only moving one direction
       (or (zero? dx) (zero? dy)) (concat x-moves y-moves)
       ;; if moving left, attempt x first
       (neg? dx) (if (hits-corner? x-moves)
                   (concat y-moves x-moves)
                   (concat x-moves y-moves))
       ;; if moving right, attempt y first
       :else (if (hits-corner? y-moves)
               (concat x-moves y-moves)
               (concat y-moves x-moves))))

    ;; avoid the hole
    #_(if (keypad corner-pos)
        (vec (concat x-moves y-moves))
        (vec (concat y-moves x-moves)))
    ;; try to default to vertical before horizontal???? I would expect this
    ;; doesn't actually matter, but I guess it does??? -- in fact, these
    ;; answers are now worse :(
    #_(if (keypad (reduce grid/move start (map grid/moves-4 y-moves)))
        (vec (concat y-moves x-moves))
        (vec (concat x-moves y-moves)))
    ;; maybe there's some rule we can derive?
    ))

(defn push-button-moves [keypad pos button-pos]
  (conj (best-path keypad pos button-pos) \A))

(defn arrowpad-move-seq
  ([moves] (arrowpad-move-seq (arrowpad->pos \A) moves))
  ([pos moves] (arrowpad-move-seq [] pos moves))
  ([next-move-seq pos [move & more-moves]]
   (let [end (arrowpad->pos move)
         moves (push-button-moves arrowpad pos end)]
     (if more-moves
       (recur (into next-move-seq moves) end more-moves)
       (into next-move-seq moves)))))

(defn numpad-move-seq
  ([moves] (numpad-move-seq (numpad->pos \A) moves))
  ([pos moves] (numpad-move-seq [] pos moves))
  ([next-move-seq pos [move & more-moves]]
   (let [end (numpad->pos move)
         moves (push-button-moves numpad pos end)]
     (if more-moves
       (recur (into next-move-seq moves) end more-moves)
       (into next-move-seq moves)))))

;; TODO: these should all be numbers instead of text
(defn move-seq
  ([code arrowpad-count] (move-seq \A code arrowpad-count))
  ([start code arrowpad-count]
   (loop [moves (numpad-move-seq (numpad->pos start) code)
          n arrowpad-count]
     (if (zero? n)
       moves
       (recur (arrowpad-move-seq moves) (dec n))))))

(defn numpad-moves
  ([code] (numpad-moves {} (numpad->pos \A) code))
  ([move-map start-pos [ch & more]]
   (let [end-pos (numpad->pos ch)
         moves (apply str (push-button-moves numpad start-pos end-pos))
         move-map' (update move-map moves (fnil inc 0))]
     (if more
       (recur move-map' end-pos more)
       move-map'))))

(defn arrowpad-moves
  [move-map]
  (apply merge-with +
         (map (fn [[moves n]]
                (loop [move-map {}
                       start-pos (arrowpad->pos \A)
                       [ch & more] moves]
                  (let [end-pos (arrowpad->pos ch)
                        moves (apply str (push-button-moves arrowpad start-pos end-pos))
                        move-map' (update move-map moves (fnil #(+ n %) 0))]
                    (if more
                      (recur move-map' end-pos more)
                      move-map'))))
              move-map)))

(defn move-count
  [code arrowpad-count]
  (loop [move-map (numpad-moves code)
         n arrowpad-count]
    (if (zero? n)
      (apply + (map (fn [[k v]] (* (count k) v)) move-map))
      (recur (arrowpad-moves move-map) (dec n)))))

(defn part2 [input]
  (->> (for [code (str/split-lines input)]
         (let [n (parse-long (re-find #"\d+" code))
               cost (move-count code 25)]
           (* n cost)))
       (apply +)))

(defn partition-after
  [f & args]
  (let [state (atom true)]
    (apply partition-by
           (fn [x]
             (let [ret @state]
               (when (f x)
                 (swap! state not))
               ret))
           args)))
(comment
  ["<A" 1032]    ; press ^ (from A)
  ["<^A" 1201]   ; press ^ (from >)
  ["<vA" 1506]   ; press v (from A)
  [">>^A" 1008]  ; press A (from <)
  [">A" 2704]    ; press A (from ^)
  [">^A" 1977]   ; press A (from v)
  ["A" 1664]     ; press A (from A)
  ["^A" 1083]    ; press A (from >)
  ["v<<A" 1479]  ; press < (from A)
  ["vA" 2284]    ; press > (from A)
  )
(comment
  (sort (arrowpad-moves (arrowpad-moves (numpad-moves "029A"))))
  (apply str (arrowpad-move-seq "v<<A"))
  (apply str (arrowpad-move-seq ">>^A"))
  (apply str (arrowpad-move-seq ">A"))
  (for [n (range 25)]
    (move-count "029A" n))

  ; A -> v = <vA
  ; A -> < = v<<A
  ; A -> ^ = <A
  ; A -> > = vA

;; so, sequences ending in A can be broken down into isolated parts (meaning
  ;; we can sort them!)
  ; <A
  ; v<<A                                   >>^A
  ; <vA          <A        A   >>^A        vA     A   <^A         >A
  ; v<<A>A>^A    v<<A>>^A  A  (seen)       <vA>^A  A   v<<A>^A>A   vA^A

  ;; . . . or can they? does <^A break that pattern? Maybe it doesn't?

  (=
   (str/join (move-seq "029A" 2))
   (str/join
    (arrowpad-move-seq
     (arrowpad-move-seq
      (numpad-move-seq "029A"))))
   (str/join
    (arrowpad-cost
     (arrowpad-cost
      (concat (push-button-moves numpad (numpad->pos \A) (numpad->pos \0))
              (push-button-moves numpad (numpad->pos \0) (numpad->pos \2))
              (push-button-moves numpad (numpad->pos \2) (numpad->pos \9))
              (push-button-moves numpad (numpad->pos \9) (numpad->pos \A)))))))
  (push-button-moves numpad [2 3] [0 0])

  (part2 "029A\n980A\n179A\n456A\n379A")
  ;; oh no
  ;; 277554934879758 -> too high
  ;; 110880490505014 -> too low
  (time (util/run part2))
  (time (part2 "029A\n980A\n179A\n456A\n379A"))
  ;; => 175396398527088 -- which is wrong, apparently correct is 154115708116294
  ;; ^^ this seems to be based on not actually picking the optimal path (I'm
  ;; just choosing horizontal over vertical by default, but I guess that's not
  ;; always good :/) -- maybe the issue is that < is always a bad choice and
  ;; needs to be ranked lower!
  ;; yikes, this seems to break down completely at larger
  )
