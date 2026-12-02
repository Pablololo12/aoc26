(ns aoc.day02.sol
  (:require [aoc.util :as u]))

(def convert (zipmap "roygbv" (range)))

(defn part1 [input]
  (->> input
       (map
        (fn [pos in]
          (if (< pos in)
            (- in pos)
            (- (+ in 6) pos)))
        (cons 0 input))
       (reduce +)))

(defn part2 [input]
  (- (* (count input) 6) (count (set input))))

(defn solve []
  (let [input (->> (u/read-lines 2)
                   (first)
                   (mapv convert))]
    [(part1 input) (part2 input)]))
