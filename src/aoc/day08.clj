(ns aoc.day08
  (:require [aoc.util :as u]
            [clojure.string :as str]))

(def TEST false)

(defn parse [input]
  (let [[seed start length] (->> (map #(str/split % #": ") input)
                                 (map second))]
    [seed (parse-long start) (parse-long length)]))

(defn find-char [seed pos]
  (if (<= pos (count seed))
    (nth seed (dec pos))
    (let [steps (reductions + (count seed) (rest (range)))
          end (first (filter #(>= % pos) steps))
          step (.indexOf steps end)
          batch-start (- end step)
          offset (- pos batch-start)]
      (find-char seed (- (* 2 step) offset)))))

(defn calculate [seed start length]
  (->> (range start (+ start length))
       (map #(find-char seed %))
       (apply str)))

(defn solve []
  (let [[seed start length] (parse (u/read-lines 8))]
    [(calculate seed start length)
     (calculate seed (+ start 100000000000000) length)]))
