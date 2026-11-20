(ns aoc.util
  (:require [clojure.string :as str]
            [aoc.downloads :as dow]))

(defn read-lines [day]
  (str/split-lines (dow/read-input day)))

(defn read-ints [day]
  (mapv parse-long (read-lines day)))

(defn read-split-input [day]
  (let [lines (read-lines day)]
    [(take-while not-empty lines)
     (drop 1 (drop-while not-empty lines))]))

(defn read-number-matrix-input [day]
  "When the input is a matrix of numbers"
  (let [lines (read-lines day)]
    (map (fn [l] (mapv #(Character/digit % 10) l)) lines)))

(defn read-maps [day character]
  "When we want to read a maze or map character can be \\@"
  (let [lines (read-lines day)]
    (set
     (for [[y l] (map-indexed vector lines)
           [x c] (map-indexed vector l)
           :when (= c character)]
       [x y]))))

(defn read-coordinates [day divider]
  "takes a divider like #\",\""
  (->> (read-lines day)
       (map #(mapv parse-long (str/split % divider)))))
