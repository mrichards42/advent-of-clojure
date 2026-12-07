(ns advent.matrix
  (:refer-clojure :exclude [identity]))

;;; Basics

(defn identity
  "Identity matrix."
  [size]
  (let [zeros (vec (repeat size (vec (repeat size 0))))]
    (reduce (fn [m i] (assoc-in m [i i] 1)) zeros (range size))))

(defn matrix? [m]
  (and (vector? m) (vector? (first m))))

(defn transpose [m]
  (apply mapv vector m))

(defn square? [m]
  (= (count m) (count (first m))))

(defn ->vector
  "Converts a 1xN or Nx1 matrix into a vector."
  [m]
  (assert (or (= 1 (count m)) (= 1 (count (first m)))))
  (if (= 1 (count m))
    (first m)
    (mapv first m)))

(defn ->column
  "Converts a vector into a Nx1 (single column) matrix."
  [v]
  (mapv vector v))

(defn ->row
  "Converts a vector into a 1xN (single row) matrix."
  [v]
  (vector v))

;;; Math

(defn- scale [n m]
  (mapv (fn [row] (mapv #(* n %) row)) m))

(defn- sumprod [as bs]
  (apply + (map * as bs)))

(defn matmult
  "Product of two matrices"
  [A B]
  (assert (= (count (first A)) (count B)))
  (let [B' (transpose B)]
    (mapv (fn [row]
            (mapv (partial sumprod row) B'))
          A)))

(defn- kind [x]
  (or (when (matrix? x) :matrix)
      (when (vector? x) :vector)
      (when (number? x) :scalar)))

(defn prod
  "Product of any combination of scalars, vectors, and matrices."
  ([a b]
   (case [(kind a) (kind b)]
     [:scalar :scalar] (* a b)
     [:scalar :vector] (mapv #(* a %) b)
     [:vector :scalar] (mapv #(* b %) a)
     [:scalar :matrix] (scale a b)
     [:matrix :scalar] (scale b a)
     [:vector :vector] (sumprod a b)
     [:matrix :vector] (->vector (matmult a (->column b)))
     [:vector :matrix] (->vector (matmult (->row a) b))
     [:matrix :matrix] (matmult a b)))
  ([a b & more]
   (reduce prod a (cons b more))))

;; https://www.dcode.fr/matrix-inverse
(defn invert
  "Inverts a square matrix, or raises if not possible"
  [m]
  (when-not (square? m) (throw (ex-info "Can only invert a square matrix" {:matrix m})))
  (case (count m)
    1 (let [[[a]] m]
        [[(/ 1 a)]])
    2 (let [[[a b] [c d]] m]
        (scale (/ 1 (- (* a d) (* b c)))
               [[d (- b)]
                [(- c) a]]))
    3 (let [[[a b c] [d e f] [g h i]] m]
        (scale (/ 1 (+ (* c e g -1)
                       (* b f g)
                       (* c d h)
                       (* a f h -1)
                       (* b d i -1)
                       (* a e i)))
               [[(- (* e i) (* f h)) (- (* c h) (* b i)) (- (* b f) (* c e))]
                [(- (* f g) (* d i)) (- (* a i) (* c g)) (- (* c d) (* a f))]
                [(- (* d h) (* e g)) (- (* b g) (* a h)) (- (* a e) (* b d))]]))
    (throw (ex-info "Can only invert a matrices up to 3x3" {:matrix m :size (count m)}))))

;;; Affine transforms

(defn translate
  "Affine transform for a translation."
  [v]
  (let [size (count v)]
    (reduce (fn [m [idx n]] (assoc-in m [idx size] n))
            (identity (inc size))
            (map-indexed vector v))))

(defn- extend-identity [m]
  (assert (square? m))
  (let [extra-row (conj (vec (repeat (count m) 0)) 1)]
    (-> (mapv #(conj % 0) m)
        (conj extra-row))))

(defn change-basis
  "Affine transform for a change of basis."
  [i* j* & more]
  (assert (apply = (count i*) (count j*) (map count more)))
  (let [size (count i*)
        vecs (list* i* j* more)]
    (assert (= size (count vecs)))
    (transpose (extend-identity vecs))))

(defn transform
  "Applies an affine transform `m` to vector `v`."
  [m v]
  (pop (prod m (conj v 1))))

(comment
  (prod 5 6) ;=> 30
  (prod 5 [1 2 3]) ;=> [5 10 15]
  (prod [1 2 3] 5) ;=> [5 10 15]
  (prod 5 [[1 2 3] [4 5 6]]) ;=> [[5 10 15] [20 25 30]]
  (prod [[1 2 3] [4 5 6]] 5) ;=> [[5 10 15] [20 25 30]]
  (prod [1 2 3] [4 5 6]) ;=> 32
  (prod [1 2] [[3 4] [5 6]]) ;=> [13 16]
  (prod [[3 4] [5 6]] [1 2]) ;=> [11 17]
  (prod [[1 2 3]
         [4 5 6]]
        [[7 8]
         [9 10]
         [11 12]])
  ;=> [[58 64] [139 154]]

  (invert [[1 2] [3 4]]) ;=> [[-2N 1N] [3/2 -1/2]]

  (invert [[1 0 0] [3 3 0] [5 2 -1]]) ;=> [[1N 0N 0N] [-1N 1/3 0N] [3N 2/3 -1N]]

  (translate [5 6]) ;=> [[1 0 5] [0 1 6] [0 0 1]]
  (change-basis [2 3] [4 5]) ;=> [[2 4 0] [3 5 0] [0 0 1]]
  (= (identity 3) (change-basis [1 0] [0 1])))
