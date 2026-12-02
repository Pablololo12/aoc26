(ns aoc.day02.sol
  (:require [aoc.util :as u]))

(defn convert [character]
  (case character
        \r 0
        \o 1
        \y 2
        \g 3
        \b 4
        \v 5
        :unkown))

(defn part1 [input]
  (->> (reduce
        (fn [[dist pos] in]
          [(+ dist (if (< pos in)
                     (- in pos)
                     (- (+ in 6) pos)))
           in])
        [0 0]
        input)
       (first)))

(defn part2 [input]
  (->> (frequencies input)
       (sort-by first)
       (reduce
        (fn [[acum pos] [new count]]
          [(+ (- acum 1) (* count 6) (- (+ pos 6) new))
           new])
        [0 0])
       (first)))

(defn solve []
  (let [input (->> (u/read-lines 2)
                   (first)
                   (map convert))]
    [(part1 input) (part2 input)]))
