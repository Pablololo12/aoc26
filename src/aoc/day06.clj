(ns aoc.day06
  (:require [aoc.util :as u]
            [clojure.string :as str]
            [clojure.set :refer [intersection]]))

(def marks {1 [47 30]
            2 [29 59]
            3 [56 35]})

(defn parse [input]
  (let [possible (into {}
                       (->> (map #(str/split % #"-") input)
                            (map (fn [[f s]]
                                   (vector (parse-long f)
                                           (mapv parse-long
                                                 (str/split s #",")))))))
        dic (merge (zipmap (mapcat second possible) (repeat []))
                   possible)]
    (reduce (fn [acc [a b]]
              (-> acc
                   (update a (fnil conj #{}) b)
                   (update b (fnil conj #{}) a)))
            {}
            (for [[a res] dic, b res] [a b]))))

(defn get-corners [dic]
  (->> (keys dic)
       (filter #(= 2 (count (dic %))))
       (set)))

(defn get-path [input]
  (let [corners (get-corners input)
        start (first corners)
        end (disj corners start)]
    (loop [path (list start)
           seen #{start}
           s start]
      (if (contains? end s)
        path
        (let [conn (remove seen (input s))
              nxt (->> (map input conn)
                       (apply intersection)
                       (remove seen)
                       (first))]
          (recur (conj path nxt) (into (conj seen nxt) conn) nxt))))))

(defn part1 [input]
  (let [path (get-path input)]
    (nth path (quot (count path) 2))))

(defn get-vertical [dic [id1 [x1 y1]] [id2 [x2 y2]]]
  (loop [seen #{id1 id2}
         coor {id1 [x1 y1]
               id2 [x2 y2]}
         left id1
         right id2
         it (inc y1)]
    (let [conn1 (set (remove seen (dic left)))
          conn2 (set (remove seen (dic right)))
          newleft (->> (filter
                        (fn [i]
                          (some conn2 (dic i)))
                        conn1)
                       (first))
          newright (->> (filter
                         (fn [i]
                           (contains? (dic newleft) i))
                         conn2)
                        (first))]
      (if (nil? newleft)
        coor
        (recur (conj seen newleft newright)
               (-> (assoc coor newleft [x1 it])
                   (assoc newright [x2 it]))
               newleft
               newright
               (inc it))))))

(defn get-edge [dic start side]
  (loop [edge [start side]]
    (let [cur (peek edge)
          nxt (->> (dic cur)
                   (remove (set edge))
                   (filter #(< (count (dic %)) 4))
                   (first))]
      (if (= 2 (count (dic cur)))
        edge
        (recur (conj edge nxt))))))

(defn get-map [dic start second]
  (let [top (get-edge dic start second)]
    (->> (map vector top (rest top) (range))
         (map (fn [[a b x]]
                (get-vertical dic [a [x 0]] [b [(inc x) 0]])))
         (apply merge))))

(defn calc-diff [[x y] [i j]]
  [(- i x) (- j y)])

(defn add-diff [[x y] [i j]]
  [(+ x i) (+ y j)])

(defn same-diff [[x y] [i j]]
  (and (= x i) (= y j)))

(defn test-map [mp]
  (let [diff (calc-diff (mp 1) (marks 1))
        diff2 (calc-diff (mp 2) (marks 2))]
    (same-diff diff diff2)))

(defn part2 [input]
  (let [corners (->> (get-corners input)
                     (mapcat (fn [i]
                               [i (first (input i))
                                i (second (input i))])))]
    (loop [cor corners]
      (if (empty? cor)
        0
        (let [mapp (get-map input (first cor) (second cor))]
          (if (test-map mapp)
            (str/join "," (add-diff (mapp 2026) (calc-diff (mapp 1) (marks 1))))
            (recur (rest (rest cor)))))))))


(defn solve []
  (let [input (parse (u/read-lines 6))]
    [(part1 input) (part2 input)]))
