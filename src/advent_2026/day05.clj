(ns advent-2026.day05
  "Rhythmic Factory"
  (:require
   [advent.util :as util]
   [clojure.set :as set]
   [clojure.string :as str]))

;;; Part 1
;; All numbers you can reach with the buttons

(defn clamp-overlong [f]
  (fn [display]
    (let [display' (f display)]
      (if (< 9999 display')
        display
        display'))))

(defn num-button [f]
  (fn [args]
    (let [num-args (mapv parse-long args)]
      (fn [display]
        (apply f display num-args)))))

(defn str-button [f]
  (fn [args]
    (fn [display]
      (parse-long (apply f (str display) args)))))

(def button-parsers
  [[#"^(\d)->(\d)$" (str-button str/replace)]
   [#"^\*(\d)$" (num-button *)]
   [#"^/(\d)$" (num-button quot)]
   [#"^(\d)$" (str-button str)]
   [#"^(bksp)$" (str-button (fn [display _] (str 0 (subs display 0 (dec (count display))))))]
   [#"^(oct)$" (num-button (fn [display _] (parse-long (format "%o" display))))]])

(defn parse-button [button]
  (some (fn [[pat f]]
          (some->> (re-find pat button) (rest) f clamp-overlong))
        button-parsers))

(defn parse-buttons [s]
  (mapv (comp parse-button second) (re-seq #"\[(.*?)\]" s)))

(defn push-buttons [buttons displays]
  (set (for [display displays
             button buttons]
         (button display))))

(defn part1 [input]
  (let [buttons (parse-buttons input)]
    (->> #{0}
         (push-buttons buttons)
         (push-buttons buttons)
         (push-buttons buttons)
         (apply +))))

(comment
  (time (util/run part1)))

;;; Part 2
;; All possible numbers that could be reached

(defn part2 [input]
  (let [buttons (parse-buttons input)]
    (loop [displays #{0}
           seen #{}]
      (let [displays' (set/difference (push-buttons buttons displays) displays seen)
            seen' (into seen displays)]
        (if (seq displays')
          (recur displays' seen')
          (apply + seen'))))))

(comment
  (time (util/run part2)))
