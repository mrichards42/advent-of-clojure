(ns advent-2026.day08
  "Word Pass"
  (:require
   [advent.util :as util]
   [clojure.math :as math]
   [clojure.string :as str]))

;;; Part 1

(defn parse-input [input]
  (let [[seed start length] (mapv #(re-find #"\S+$" %) (str/split-lines input))]
    {:seed seed
     :start (parse-long start)
     :length (parse-long length)}))

(defn subs-1 [str start end]
  (subs str (dec start) (dec end)))

(defn naive-step [seed n]
  (str seed (str/join (reverse (subs-1 seed n (+ n n))))))

(defn part1 [input]
  (let [{:keys [seed start length]} (parse-input input)
        result (->> (reductions naive-step seed (range 1 10000))
                    (drop-while #(< (count %) (+ start length)))
                    (first))]
    (subs-1 result start (+ start length))))

(comment
  (= "abcdeacbedccaedebcaecdebcaaccdebcdeaccdebbedeaccdeacbedeaccdceacbedeacc"
     (reduce naive-step "abcde" (range 1 12)))

  (time (util/run part1)))

;;; Part 2
;; Same but plus 100 trillion

;; Start from the goal, and progressively "fold" (reflect) across a pivot point
;; to find where the index will land at an earlier iteration. The length of the
;; string after each iteration is the {step}th triangular number plus the seed
;; length: (+ (count seed) (triang step)).

(defn triang [n]
  (/ (* n (inc n)) 2))

(defn triang-root [x]
  (/ (dec (math/sqrt (inc (* 8 x)))) 2))

(defn steps-required
  "Number of steps required to have a string of at least `len` given `seed`."
  [seed len]
  ;; length of the string is
  ;;   (+ (count seed) (triang step))
  ;; so we need the inequality
  ;;   len < (+ (count seed) (triang step)))
  ;; or rearranging
  ;;   (- len (count seed)) < (triang step)
  ;;   (triang-root (- len (count seed))) < step
  ;; so take the ceiling to get the required step
  (long (math/ceil (triang-root (- len (count seed))))))

;; Each step is essentially "folding" the existing string about a pivot point,
;; e.g. for the sample length-5 seed:
;;
;; Step 6:    [       ]
;; abcdeacbedccaedebcae
;;      ^^^^^^    |_______ folds at 'd' (pos 16)
;;
;; Step 7:      [           ]
;; abcdeacbedccaedebcaecdebca
;;       ^^^^^^^      |________ folds at 'e' (pos 20)
;;
;; Step 8:        [                ]
;; abcdeacbedccaedebcaecdebcaaccdebc
;;        ^^^^^^^^         L___________ folds between 'b' and 'c' (pos 24.5)

(defn pivot
  "Folding pivot point for `step` with the given `seed`."
  [seed step]
  (let [len-at-prev-step (+ (count seed) (triang (dec step)))]
    ;; This is the midpoint of the section marked by [ ] brackets in the above
    ;; examples, i.e. this expression, but simplified
    ;; (+ (* 2 step)
    ;;    (/ (- len-at-prev-step (* 2 step) 2)))
    (+ (/ len-at-prev-step 2) step)))

(defn collapse-1
  "Collapse position `x` back to where it would have been at an earlier step."
  [seed x]
  (let [step (steps-required seed x)
        fold-length (- x (pivot seed step))]
    (long (- x (* 2 fold-length)))))

(defn collapse [seed x]
  (if (<= x (count seed))
    (get seed (dec x)) ; 1-based
    (recur seed (collapse-1 seed x))))

(defn part2 [input]
  (let [{:keys [seed start length]} (parse-input input)]
    (apply str (mapv #(collapse seed %) (range (+ 100000000000000 start) (+ 100000000000000 start length))))))

(comment
  ;; sample result
  (= "edebcaac"
     (apply str (mapv #(collapse "abcde" %) (range (+ 100000000000000 60) (+ 100000000000000 60 8)))))

  ;; make sure this still solves part 1
  (= (util/run part1)
     (let [{:keys [seed start length]} (parse-input (util/data))]
       (apply str (mapv #(collapse seed %) (range start (+ start length))))))

  (time (util/run part2)))
