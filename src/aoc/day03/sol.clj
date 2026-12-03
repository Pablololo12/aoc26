(ns aoc.day03.sol
  (:require [aoc.util :as u]))

(defn reciprocate1 [[x1 y1] [x2 y2]]
  (let [xd (- x2 x1)
        yd (- y2 y1)]
    [(- x1 yd) (+ y1 xd)]))

(defn reciprocate2 [[x1 y1] [x2 y2]]
  (let [xd (- x2 x1)
        yd (- y2 y1)]
    [(- x2 yd) (+ y2 xd)]))

(defn check-square [x y yo md]
  (let [xo (+ (- yo y) x)
        diag (contains? (md xo) yo)
        nex (contains? (md xo) y)]
        (if (and diag nex) 1 0)))

(defn find-square [[x y] md]
  (let [samex (md x)
        ylist (filter #(< y %) samex)]
    (if (or (nil? samex) (nil? ylist))
      0
      (reduce +
              (map #(check-square x y % md)
                   ylist)))))

(defn part1 [input mdic]
  (loop [in input, md mdic, acc 0]
    (if (empty? in)
      acc
      (recur (rest in) md
             (+ acc (find-square (first in) md))))))

(defn reciprocates-exist [[x1 y1] [x2 y2] md]
  (let [diag (contains? (md x1) y1)
        nex (contains? (md x2) y2)]
    (if (and diag nex) 1 0)))

(defn find-rotated [[x y] in md]
  (->> in
   (map
    (fn [[xa ya]]
      (if (and (> xa x) (>= ya y))
        (reciprocates-exist
         (reciprocate1 [x y] [xa ya])
         (reciprocate2 [x y] [xa ya])
         md)
        0)))
   (reduce +)))

(defn part2 [input mdic]
  (loop [in input, md mdic, acc 0]
    (if (empty? in)
      acc
      (recur (rest in) md
             (+ acc (find-rotated (first in) input md))))))

(defn solve []
  (let [input (u/read-maps 3 \#)
        mdic (update-vals
                 (group-by first input)
                 #(set (map second %)))]
    [(part1 input mdic) (part2 input mdic)]))
