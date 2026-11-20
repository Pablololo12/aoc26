(ns aoc.all)

(defn -main []
  (let [total (atom 0.0)]
    (doseq [n (range 1 13)]
      (let [ns-sym (symbol (format "aoc.day%02d.sol" n))]
        (println (format "=== Day %02d ===" n))
        (try
          (require ns-sym)
          (let [start (System/nanoTime)
                [p1 p2] ((resolve (symbol (str ns-sym) "solve")))
                elapsed-ms (/ (- (System/nanoTime) start) 1e6)]
            (swap! total + elapsed-ms)
            (println "Part 1:" p1)
            (println "Part 2:" p2)
            (println (format "Time:   %.2f ms" elapsed-ms)))
          (catch Exception e
            (println "  ERROR:" (.getMessage e))))))
    (println (format "%nTotal: %.2f ms" @total))
    (shutdown-agents)))
