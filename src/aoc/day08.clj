(ns aoc.day08
  (:require [aoc.util :as u]
            [clojure.string :as str]))

(defn parse [input]
  (let [[seed start length] (->> (map #(str/split % #": ") input)
                                 (map second))]
    [seed (parse-long start) (parse-long length)]))

(defn find-char [seed pos]
  (let [n (count seed)]
    (if (<= pos n)
      (nth seed (dec pos))
      (let [step (loop [k 1]
                   (if (>= (+ n (quot (* k (inc k)) 2)) pos) k (recur (inc k))))
            batch-start (+ n (quot (* (dec step) step) 2))
            offset (- pos batch-start)]
        (find-char seed (- (* 2 step) offset))))))

(defn calculate [seed start length]
  (->> (range start (+ start length))
       (map #(find-char seed %))
       (apply str)))

(defn solve []
  (let [[seed start length] (parse (u/read-lines 8))]
    [(calculate seed start length)
     (calculate seed (+ start 100000000000000) length)]))
