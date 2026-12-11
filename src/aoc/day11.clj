(ns aoc.day11
  (:require [aoc.util :as u]
            [clojure.string :as str]))

(def TEST false)

(defn get-op [line]
  (str/split (second (str/split line #" = ")) #" if "))

(defn parse-op [[op]]
  (let [[a b] (map parse-long (str/split op #" [+-] "))]
    (if (nil? a)
      (fn [i] (+ i b))
      (fn [i] (- a i)))))

(defn parse-if [[op cond]]
  (let [oop (parse-op [op])
        com (if (str/includes? cond ">") > <)
        [a b] (str/split cond #" [><] ")
        bn (parse-long b)]
    (fn [i] (if (com i bn) (oop i) i))))

(defn parse [input]
  (let [op (get-op input)]
    (if (second op)
      (parse-if op)
      (parse-op op))))

(defn calculate [input]
  (reduce (fn [acc f] (f acc)) 2026 input))

(defn range-op [[op] [lo hi ac]]
  (let [[a b] (map parse-long (str/split op #" [+-] "))]
    (if (nil? a)
      [(+ lo b) (+ hi b) ac]
      [(- a hi) (- a lo) ac])))

(defn range-if-op [op com val [b t ac :as rang]]
  (let [gt? (= com >)]
    (cond
      (and gt? (<= b val) (< val t))       [[b val ac] (range-op [op] [(inc val) t ac])]
      (and (not gt?) (< b val) (<= val t)) [(range-op [op] [b (dec val) ac]) [val t ac]]
      (com b val)                          [(range-op [op] rang)]
      :else                                [rang])))

(defn range-if [[op cnd] acc]
  (let [com (if (str/includes? cnd ">") > <)
        b (parse-long (second (str/split cnd #" [><] ")))]
    (mapcat #(range-if-op op com b %) acc)))

(defn merge-ranges [ranges]
  (let [deltas (reduce (fn [m [lo hi w]]
                         (-> m
                             (update lo (fnil + 0) w)
                             (update (inc hi) (fnil + 0) (- w))))
                       (sorted-map)
                       ranges)]
    (->> (reductions (fn [[_ w] [x dw]] [x (+ w dw)]) [nil 0] deltas)
         (rest)
         (partition 2 1)
         (keep (fn [[[x w] [nx _]]] (when (pos? w) [x (dec nx) w]))))))

(defn range-step [line acc]
  (let [op (get-op line)]
    (merge-ranges
     (if (second op)
       (range-if op acc)
       (map #(range-op op %) acc)))))

(defn calculate-ranges [input lo hi]
  (->> (reduce (fn [acc line] (range-step line acc)) [[lo hi 1]] input)
       (filter (fn [[b t _]] (<= b 2026 t)))
       (map last)
       (reduce + 0)))

(defn solve []
  (let [input (u/read-lines 11)
        ops (map parse input)]
    [(calculate ops)
     (calculate-ranges input -100000000000000000 (dec 100000000000000000))]))
