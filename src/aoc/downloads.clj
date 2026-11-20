(ns aoc.downloads
  (:require [clojure.string :as str]))

(def year 2026)

(def cookie (slurp "cookie")) ;; Make sure to have a file called cookie with the session

(defn download-input [day]
  (let [conn (doto (.openConnection
                    (java.net.URL. (format "https://adventofcode.com/%d/day/%d/input" year day)))
               (.setRequestProperty "Cookie" (str "session=" cookie)))]
    (spit (format "input/day%02d.txt" day) (slurp (.getInputStream conn)))))

(defn read-in [day]
  (let [f (format "input/day%02d.txt" day)]
    (when-not (.exists (java.io.File. f))
      (download-input day))
    (slurp f)))

(defn download-test [day]
  (let [conn (doto (.openConnection
                    (java.net.URL. (format "https://adventofcode.com/%d/day/%d" year day)))
               (.setRequestProperty "Cookie" (str "session=" cookie)))
        htm (slurp (.getInputStream conn))]
    (->>
     (re-seq #"(?s)<pre><code>(.*)</code></pre>" htm)
     (map second)
     (first)
     (spit (format "input/day%02d_test.txt" day)))))

(defn read-test [day]
  (let [f (format "input/day%02d_test.txt" day)]
    (when-not (.exists (java.io.File. f))
      (download-test day))
    (slurp f)))

(defn is-test? [day]
  (some-> (find-ns (symbol (format "aoc.day%02d.sol" day)))
          (ns-resolve 'TEST)
          deref))

(defn read-input [day]
  (if (is-test? day)
    (read-test day)
    (read-in day)))
