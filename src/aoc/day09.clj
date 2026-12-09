(ns aoc.day09
  (:require [aoc.util :as u]
            [clojure.set :as set]))

(def pipes
  {#{[-1 0] [1 0]}  \-
   #{[0 -1] [0 1]}  \|
   #{[1 0] [0 1]}   \F
   #{[1 0] [0 -1]}  \L
   #{[-1 0] [0 1]}  \7
   #{[-1 0] [0 -1]} \J})

(def openings (set/map-invert pipes))

(defn parse [input]
  (into {}
        (for [[y l] (map-indexed vector input)
              [x c] (map-indexed vector l)]
          [[x y] c])))

(defn diff [[x y] [i j]]
  [(- x i) (- y j)])

(defn add [[x y] [i j]]
  [(+ x i) (+ y j)])

(defn get-around [[x y]]
  (vector [(dec x) y] [(inc x) y] [x (dec y)] [x (inc y)]))

(defn can-connect [in coor prev]
  (let [[x y :as dif] (diff coor prev)]
    (case (in coor)
      nil false
      \. true
      \# false
      \- (= y 0)
      \| (= x 0)
      \F (or (= y -1) (= x -1))
      \L (or (= dif [0 1]) (= dif [-1 0]))
      \7 (or (= dif [0 -1]) (= dif [1 0]))
      \J (or (= y 1) (= x 1)))))

(defn candidates [in pos]
  (let [around   (filter #(can-connect in % pos) (get-around pos))
        possible (set (map #(diff % pos) around))
        certain  (set (map #(diff % pos) (remove #(= (in %) \.) around)))]
    (for [[dirs shape] pipes
          :when (and (set/subset? certain dirs)
                     (set/subset? dirs possible))]
      shape)))

(defn broken? [in]
  (some (fn [[pos c]]
          (or (and (= c \.) (empty? (candidates in pos)))
              (some #(not (can-connect in (add pos %) pos)) (openings c))))
        in))

(defn solve-space [in x y]
  (let [cs (candidates in [x y])]
    (if (= (count cs) 1) (first cs) \.)))

(defn fill-step [in]
  (into {} (for [[[x y :as pos] c] in]
             [pos (if (= c \.) (solve-space in x y) c)])))

(defn loop-size [in start]
  (loop [prev nil, pos start, n 1]
    (let [nxt (->> (openings (in pos)) (map #(add pos %)) (remove #{prev}) first)]
      (if (= nxt start) n (recur pos nxt (inc n))))))

(defn one-loop? [in]
  (let [cells (remove #(= (in %) \#) (keys in))]
    (= (loop-size in (first cells)) (count cells))))

(defn walk [in start]
  (loop [prev nil, pos start, cells [start]]
    (let [nxt (->> (openings (in pos)) (map #(add pos %)) (remove #{prev}) first)]
      (cond
        (= nxt start)   [cells true]
        (= (in nxt) \.) [cells false]
        :else           (recur pos nxt (conj cells nxt))))))

(defn small-loop? [in]
  (loop [todo (seq (keys in)), seen #{}]
    (when-let [[p & more] todo]
      (if (or (seen p) (not (openings (in p))))
        (recur more seen)
        (let [[cells closed] (walk in p)]
          (or closed (recur more (into seen cells))))))))

(defn fill [in]
  (loop [i in]
    (let [next (fill-step i)]
      (if (= next i)
        next
        (recur next)))))

(def print-cost {\| 2 \- 3 \F 5 \7 7 \L 11 \J 13})

(defn printing-cost [in]
  (reduce + (for [[[x y] c] in
                  :when (print-cost c)]
              (* (print-cost c) (+ 1 y (* 1000 x))))))

(defn search [in]
  (let [in (fill in)]
    (when-not (broken? in)
      (let [dots (filter #(= (in %) \.) (keys in))]
        (cond
          (empty? dots)     (when (one-loop? in) in)
          (small-loop? in)  nil
          :else
          (let [pos (apply min-key (fn [[x y]] (+ x (* 1000 y))) dots)]
            (some #(search (assoc in pos %)) (candidates in pos))))))))

(defn solve []
  (let [input (fill (parse (u/read-lines 9)))]
    [(printing-cost input) (printing-cost (search input))]))
