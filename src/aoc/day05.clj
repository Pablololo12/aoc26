(ns aoc.day05
  (:require [aoc.util :as u]
            [clojure.string :as str]))

(defn parse-case [case]
  (cond
    (= (first case) \*) (let [num
                             (parse-long (subs case 1))]
                         (fn [i] (* i num)))
    (= (first case) \/) (let [num
                             (parse-long (subs case 1))]
                         (fn [i] (quot i num)))
    (= case "oct") (fn [i]
                     (parse-long (Long/toString i 8)))
    (= case "bksp") (fn [i] (quot i 10))
    (str/includes? case ">") (let [f (first case)
                                   l (last case)]
                               (fn [i]
                                 (parse-long
                                  (str/replace (Long/toString i) f l))))
    :else (let [num (parse-long case)]
            (fn [i] (+ (* i 10) num)))))

(defn parse [input]
  (->> (str/split (first input) #" ")
       (map #(subs % 1 (dec (count %))))
       (map parse-case)))

(defn part1 [input]
  (->> (for [x input
             y input
             z input]
         (vector x y z))
       (map (fn [[x y z]]
              (z (y (x 0)))))
       (set)
       (reduce +)))

(defn part2 [input]
  (reduce +
          (loop [seen #{0}
                 open #{0}]
            (if (empty? open)
              seen
              (let [op (->> (for [o open
                                  i input]
                              (i o))
                            (remove seen)
                            (filter #(> 10000 %))
                            (set))]
                (recur (into seen op) op))))))

(defn solve []
  (let [input (parse (u/read-lines 5))]
    [(part1 input) (part2 input)]))
