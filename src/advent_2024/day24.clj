(ns advent-2024.day24
  "Crossed Wires"
  (:require [advent.util :as util]
            [clojure.string :as str]))

(def example
  (util/example-input
   "x00: 1
   x01: 0
   x02: 1
   x03: 1
   x04: 0
   y00: 1
   y01: 1
   y02: 1
   y03: 1
   y04: 1
   
   ntg XOR fgs -> mjb
   y02 OR x01 -> tnw
   kwq OR kpj -> z05
   x00 OR x03 -> fst
   tgd XOR rvg -> z01
   vdt OR tnw -> bfw
   bfw AND frj -> z10
   ffh OR nrd -> bqk
   y00 AND y03 -> djm
   y03 OR y00 -> psh
   bqk OR frj -> z08
   tnw OR fst -> frj
   gnj AND tgd -> z11
   bfw XOR mjb -> z00
   x03 OR x00 -> vdt
   gnj AND wpb -> z02
   x04 AND y00 -> kjc
   djm OR pbm -> qhw
   nrd AND vdt -> hwm
   kjc AND fst -> rvg
   y04 OR y02 -> fgs
   y01 AND x02 -> pbm
   ntg OR kjc -> kwq
   psh XOR fgs -> tgd
   qhw XOR tgd -> z09
   pbm OR djm -> kpj
   x03 XOR y03 -> ffh
   x00 XOR y04 -> ntg
   bfw OR bqk -> z06
   nrd XOR fgs -> wpb
   frj XOR qhw -> z04
   bqk OR frj -> z07
   y03 OR x01 -> nrd
   hwm AND bqk -> z03
   tgd XOR rvg -> z12
   tnw OR pbm -> gnj
   "))

;;; Part 1

(defn parse-input [input]
  (let [[wires gates] (str/split input #"\n\n")]
    {:wires (into {} (for [line (str/split-lines wires)
                           :let [[wire value] (str/split line #": ")]]
                       [wire (= 1 (parse-long value))]))
     :gates (vec
             (for [line (str/split-lines gates)
                   :let [[_ a op b out]
                         (re-matches #"^(.*) (XOR|AND|OR) (.*) -> (.*)" line)]]
               [(keyword (str/lower-case op)) a b out]))}))

(defn xor [a b]
  (and (or a b)
       (not (and a b))))

(defn eval-1 [{:keys [wires] :as state} gate]
  (let [[op a b out] gate]
    (if (and (contains? wires a) (contains? wires b))
      (assoc-in state [:wires out]
                (case op
                  :and (and (wires a) (wires b))
                  :or (or (wires a) (wires b))
                  :xor (xor (wires a) (wires b))))
      (update state :gates conj gate))))

(defn eval-wires [state]
  (let [state' (reduce eval-1 (assoc state :gates []) (:gates state))]
    (if (= state state')
      state
      (recur state'))))

(defn get-number [{:keys [wires]} wire-prefix]
  (let [binary (->> wires
                    (filter #(str/starts-with? (key %) wire-prefix))
                    (sort-by key)
                    (reverse)
                    (map #(if (val %) 1 0))
                    (str/join))]
    (Long/parseLong binary 2)))

(defn part1 [input]
  (let [done (eval-wires (parse-input input))]
    (get-number done "z")))

(comment
  (part1 example)
  (time (util/run part1)))

;;; Part 2

(defn find-gate [partial-gate gates]
  (let [n (count partial-gate)
        ;; flip inputs
        backwards-gate (assoc partial-gate
                              1 (partial-gate 2)
                              2 (partial-gate 1))]
    (first (filter (fn [g]
                     (or (= partial-gate (take n g))
                         (= backwards-gate (take n g))))
                   gates))))

(defn input? [wire]
  (and wire (or (str/starts-with? wire "x") (str/starts-with? wire "y"))))

(defn output? [wire]
  (and wire (str/starts-with? wire "z")))

(defn rename-gate [rename-map [op a b out]]
  [op (rename-map a a) (rename-map b b) (rename-map out out)])

(defn swap-outputs [swap-map [op a b out]]
  [op a b (swap-map out out)])

;; adder looks like
;; X xor Y -> tmp1
;; tmp1 xor C[n-1] -> Z
;; X and Y -> tmp2
;; tmp1 and C[n-1] -> tmp3
;; tmp2 or tmp3 -> C
;; - X = input
;; - Y = input
;; - Z = sum bit
;; - C = carry bit
(defn recognize-adder [gates named-wires idx]
  (let [x (format "x%02d" idx)
        y (format "y%02d" idx)
        z (format "z%02d" idx)
        c (format "c%02d" idx)
        c-1 (named-wires (format "c%02d" (dec idx)))]
    (if (= 0 idx)
      ;; first one is a half adder (no carry input)
      (let [sum-gate (find-gate [:xor x y] gates)
            carry-gate (find-gate [:and x y] gates)]
        {:sum sum-gate
         :carry carry-gate
         :named (assoc named-wires
                       c (last carry-gate)
                       z (last sum-gate))})
      ;; others are full adders (with carry input)
      (let [[_ _ _ tmp1] (find-gate [:xor x y] gates)
            [_ _ _ tmp2] (find-gate [:and x y] gates)
            [_ _ _ tmp3] (find-gate [:and tmp1 c-1] gates)
            sum-gate (find-gate [:xor tmp1 c-1] gates)
            carry-gate (find-gate [:or tmp2 tmp3] gates)]
        (cond
          ;; incorrect sum output means z and the sum output are swapped
          (and (last sum-gate) (not (output? (last sum-gate))))
          {:swap {z (last sum-gate) (last sum-gate) z}}
          ;; missing tmp3 means tmp1 and tmp2 are swapped (or missing c-1)
          (and (not tmp3) tmp1 tmp2)
          {:swap {tmp1 tmp2 tmp2 tmp1}}
          ;; no problems
          (and sum-gate carry-gate)
          {:sum sum-gate
           :carry carry-gate
           :named (assoc named-wires
                         c (last carry-gate)
                         z (last sum-gate))}
          ;; unknown problem
          :else
          (throw (ex-info "Error recognizing adder"
                          {:idx idx
                           :tmp1 tmp1
                           :tmp2 tmp2
                           :tmp3 tmp3
                           :sum sum-gate
                           :carry sum-gate})))))))

(defn recognize-all-adders
  ([gates] (recognize-all-adders gates #{} {} 0
                                 (->> (map last gates)
                                      (filter #(str/starts-with? % "z"))
                                      (map #(parse-long (subs % 1)))
                                      (apply max))))
  ([gates swapped-gates named-wires idx max-idx]
   (if (= max-idx idx)
     swapped-gates
     (let [{:keys [named swap] :as result} (recognize-adder gates named-wires idx)]
       (if swap
         (recur (map (partial swap-outputs swap) gates)
                (into swapped-gates (keys swap))
                named-wires
                idx
                max-idx)
         (recur gates swapped-gates named (inc idx) max-idx))))))

(defn part2 [input]
  (let [{:keys [gates]} (parse-input input)
        swaps (recognize-all-adders gates)]
    (str/join "," (sort swaps))))

(defn wire-graph [{:keys [gates]}]
  (flatten
   ["digraph {"
    (map (fn [[op a b out]]
           (let [gate (str a "_" (name op) "_" b)]
             (str
              (format "%s -> %s; %s -> %s; %s -> %s; " a gate b gate gate out)
              (format "%s[style=filled; fillcolor=%s];"
                      out
                      (condp re-matches out
                        #"^c\d\d" "mediumpurple"
                        #"z\d\d" "gray"
                        "white"))
              (format "%s[label=%s; style=filled; fillcolor=%s];"
                      gate (name op)
                      (case op
                        :and "green"
                        :or "yellow"
                        :xor "cyan")))))
         gates)
    "}"]))

(comment
  (time (util/run part2)))
