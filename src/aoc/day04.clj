(ns aoc.day04
  (:require [aoc.util :as u]))

(defn test-len [in len]
  "We don't really need to test anything, just compress
the characters that are not ? into a map and check if any
collides"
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
  (->> (count line)
       (inc)
       (range (max 1
                   (count
                    (remove #{\?}
                            (set line)))))
       (filter
        #(test-len line %))
       (first)))

(defn part1 [input]
  (reduce + (map check-line input)))

(defn part2 [input]
  (check-line input))

(defn solve []
  (let [input (u/read-lines 4)]
    [(part1 input) (part2 (apply str input))]))
