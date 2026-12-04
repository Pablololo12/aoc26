(ns aoc.day04
  (:require [aoc.util :as u]))

(defn test-len
  "We don't really need to test anything, just compress
  the characters that are not ? into a map and check if any
  collides"
  [in len]
  (let [indx (->>
              (map-indexed
               (fn [i c] [c (mod i len)])
               in)
              (filter (fn [[c i]] (not= c \?))))]
    (->> (update-vals
             (group-by second indx)
             #(set (map first %)))
         (vals)
         (every? #(<= (count %) 1)))))

(defn check-line [line]
  (->> (inc (count line))
       (range 1)
       (some #(when (test-len line %) %))))

(defn solve []
  (let [input (u/read-lines 4)]
    [(reduce + (map check-line input))
     (check-line (apply str input))]))
