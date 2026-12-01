(ns aoc.day01.sol
  (:require [aoc.util :as u]))

(defn sol [input order]
  (->> (frequencies input)
       (sort-by val order)
       (take 3)
       (map first)
       (reduce *)))

(defn solve []
  (let [input (u/read-ints 1)]
    [(sol input >) (sol input <)]))
