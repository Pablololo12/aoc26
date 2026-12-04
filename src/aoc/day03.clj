(ns aoc.day03
  (:require [aoc.util :as u]))

(defn reciprocates-exist [[x1 y1] [x2 y2] md]
  (let [diag (contains? (md x1) y1)
        nex (contains? (md x2) y2)]
    (if (and diag nex) 1 0)))

(defn find-rotated
  "The only difference between both parts is that part 1
  the square has to have the first 2 points on the same y"
  [[x y] in md comparator]
  (->> in
   (map
    (fn [[xa ya]]
      (if (and (> xa x) (comparator ya y))
        (reciprocates-exist
         [(- x (- ya y)) (+ y (- xa x))]
         [(- xa (- ya y)) (+ ya (- xa x))]
         md)
        0)))
   (reduce +)))

(defn part1 [input mdic]
  (reduce + (map #(find-rotated % input mdic =) input)))

(defn part2 [input mdic]
  (reduce + (map #(find-rotated % input mdic >=) input)))

(defn solve
  "We get the position of all the # in the file. Then
  we create a hash map of all the points that share same
  x and list the ys"
  []
  (let [input (u/read-maps 3 \#)
        mdic (update-vals
                 (group-by first input)
                 #(set (map second %)))]
    [(part1 input mdic) (part2 input mdic)]))
