(ns aoc.day11
  (:require [aoc.util :as u]
            [clojure.string :as str]))

(def TEST true)

(defn parse-op [[op]]
  (let [[a b] (str/split op #" [+-] ")
        an (parse-long a)
        bn (parse-long b)
        opp (if (str/includes? op "+") + -)]
    (if (nil? an)
      (fn [i] (opp i bn))
      (fn [i] (opp an i)))))

(defn parse-if [[op cond]]
  (let [oop (parse-op [op])
        com (if (str/includes? cond ">") > <)
        [a b] (str/split cond #" [><] ")
        bn (parse-long b)]
    (fn [i] (if (com i bn) (oop i) i))))

(defn parse [input]
  (let [op (str/split
            (second (str/split input #" = "))
            #" if ")]
    (if (second op)
      (parse-if op)
      (parse-op op))))

(defn parse-op-r [[op]]
  (let [[a b] (str/split op #" [+-] ")
        an (parse-long a)
        bn (parse-long b)]
    (if (str/includes? op "+")
      (fn [i] (vector (- i bn)))
      (fn [i] (vector (- an i))))))

(defn parse-if-r [[op cond]]
  (let [oop (parse-op-r [op])
        com (if (str/includes? cond ">") > <)
        [a b] (str/split cond #" [><] ")
        bn (parse-long b)]
    (fn [i]
      (let [[prev] (oop i)]
        (cond-> []
          (not (com i bn)) (conj i)
          (com prev bn)    (conj prev))))))

(defn parse-r [input]
  (let [op (str/split
            (second (str/split input #" = "))
            #" if ")]
    (if (second op)
      (parse-if-r op)
      (parse-op-r op))))

(defn calculate [input]
  (reduce (fn [acc f] (f acc)) 2026 input))

(defn revert_ [input]
  (count (reduce (fn [acc f] (mapcat f acc)) [2026] input)))

(defn revert [input]
  (sort (reduce (fn [acc f] (mapcat f acc)) [2026] input)))

(defn solve []
  (let [input (map parse (u/read-lines 11))
        input-r (reverse (map parse-r (u/read-lines 11)))]
    [(calculate input) (revert input-r)]))
