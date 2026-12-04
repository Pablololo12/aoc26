(ns aoc.day04
  (:require [aoc.util :as u]))

(defn test-len
  [in len]
  (let [n (count in)]
    (every? (fn [i]
              (->> (range i n len)
                   (map #(nth in %))
                   (remove #{\?})
                   (distinct)
                   (next)
                   (nil?)))
     (range len))))

(defn check-line [line]
  (->> (inc (count line))
       (range 1)
       (some #(when (test-len line %) %))))

(defn solve []
  (let [input (u/read-lines 4)]
    [(reduce + (map check-line input))
     (check-line (apply str input))]))
