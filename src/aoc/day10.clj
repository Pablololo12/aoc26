(ns aoc.day10
  (:require [aoc.util :as u]
            [clojure.string :as str]))

(defn read-map [lines characters]
  (set
   (for [[y l] (map-indexed vector lines)
         [x c] (map-indexed vector l)
         :when (contains? characters c)]
     [x y])))

(defn get-map [lines]
  [(read-map lines #{\. \@ \S})
   (read-map lines #{\@})
   (read-map lines #{\S})])

(defn split-maps [lines]
  (->> lines
       (partition-by str/blank?)
       (remove #(str/blank? (first %)))))

(def moves [[-1 0] [1 0] [0 -1] [0 1]])

(defn add [[x y] [i j]]
  [(+ x i) (+ y j)])

(defn get-news [paths seen open]
  (set (mapcat (fn [o]
                 (->> (map #(add o %) moves)
                      (remove seen)
                      (filter paths)))
               open)))

(defn get-weights [paths starts]
  (loop [open starts
         seen (into {} (map #(vector % 0) starts))
         distance 1]
    (if (empty? open)
      seen
      (let [news (get-news paths seen open)]
        (recur news
               (into seen (map #(vector % distance) news))
               (inc distance))))))

(defn move [paths robots dir]
  (mapv (fn [p]
          (let [q (add p dir)]
            (if (paths q) q p)))
        robots))

(defn astar [input]
  (let [[paths starts ends] (get-map input)
        weights (get-weights paths ends)
        h (fn [robots] (apply max (map weights robots)))
        start (vec starts)]
    (loop [queue (sorted-set [(h start) 0 start])
           best {start 0}]
      (when-let [[_ g robots :as item] (first queue)]
        (let [queue (disj queue item)]
          (cond
            (every? ends robots) g
            (> g (best robots)) (recur queue best)
            :else
            (let [g2 (inc g)
                  nexts (for [d moves
                              :let [r (move paths robots d)]
                              :when (< g2 (best r Long/MAX_VALUE))]
                          r)]
              (recur (into queue (map #(vector (+ g2 (h %)) g2 %) nexts))
                     (into best (map vector nexts (repeat g2)))))))))))

(defn part1 [input]
  (apply * (map (fn [lines]
                  (let [[paths starts ends] (get-map lines)
                        weights (get-weights paths ends)]
                    (apply + (map weights starts))))
                (split-maps input))))

(defn part2 [input]
  (apply * (map astar (split-maps input))))

(defn solve []
  (let [input (u/read-lines 10)]
    [(part1 input)
     (part2 input)]))
