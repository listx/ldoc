#!/usr/bin/env bb
;; Usage: bb bench/passes.bb LDOC DIR COMMAND [THREADS...]
(require '[babashka.process :as p] '[clojure.string :as str])

(defn run [program dir command threads]
  (let [start (System/nanoTime)
        env {"LDOC_TIMINGS" "1" "CINCH_THREADS" (str threads)}
        {:keys [exit err]} (p/sh {:dir dir :extra-env env} program command)
        total (/ (- (System/nanoTime) start) 1e6)
        times (keep #(re-matches #"(.+) (\d+) us" %) (str/split-lines err))]
    (when-not (zero? exit)
      (println err)
      (System/exit 1))
    (conj (mapv (fn [[_ pass us]] [pass (/ (parse-long us) 1e3)]) times) ["total" total])))

(defn median [xs] (nth (sort xs) (quot (count xs) 2)))

(let [[program dir command & threads] *command-line-args*
      threads (or threads ["1" "2" "4" "6" "8" "12"])
      results (doall (for [n threads]
                (do (run program dir command n)
                    (doall (repeatedly 5 #(run program dir command n))))))
      passes (map first (ffirst results))]
  (println (format "%-14s" command) (str/join (map #(format "%9s" %) threads)))
  (doseq [i (range (count passes))]
    (println (format "%-14s" (nth passes i))
      (str/join (map (fn [runs] (format "%9.1f" (median (map #(second (nth % i)) runs)))) results)))))
