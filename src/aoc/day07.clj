(ns aoc.day07
  (:require [aoc.util :as u]
            [clojure.string :as str]))

(defn parse-line [line]
  (condp re-matches line
    #"([A-Z]+) is at (\d+),(\d+)"
    :>> (fn [[_ k x y]] {:c {k 1} :r [(parse-long x) (parse-long y)]})

    #"([A-Z]+) is ([+-]?\d+),([+-]?\d+) from ([A-Z]+)"
    :>> (fn [[_ k dx dy other]] {:c {k 1, other -1} :r [(parse-long dx) (parse-long dy)]})

    #"([A-Z]+) is between ([A-Z]+) and ([A-Z]+)"
    :>> (fn [[_ k a b]] {:c (merge-with + {k 2} {a -1} {b -1}) :r [0 0]})))

(defn eliminate [row p prow]
  (if-let [f (get-in row [:c p])]
    {:c (into {} (remove (comp zero? val))
              (merge-with + (:c row) (update-vals (:c prow) #(* (- f) %))))
     :r (mapv - (:r row) (mapv #(* f %) (:r prow)))}
    row))

(defn add-row [pivots row]
  (let [row (reduce-kv eliminate row pivots)]
    (if (empty? (:c row))
      pivots
      (let [[p f] (first (:c row))
            prow  {:c (update-vals (:c row) #(/ % f))
                   :r (mapv #(/ % f) (:r row))}]
        (-> (update-vals pivots #(eliminate % p prow))
            (assoc p prow))))))

(defn solve []
  (let [lines (u/read-lines 7)
        pivots (reduce add-row {} (map parse-line lines))
        {part1 :r} (pivots "SHOVEL")
        {part2 :r} (pivots "X")]
    [(str/join "," part1)
     (str/join "," part2)]))
