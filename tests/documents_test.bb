#!/usr/bin/env bb
(require '[babashka.process :as p]
         '[clojure.string :as str])

(def program (or (System/getenv "LDOC") "build/ldoc"))

(defn command [& args]
  (:out (p/sh (into ["timeout" "60"] args))))

(defn compare-outlines [file]
  (let [want (str/split-lines (command "bb" "experiments/grammar/check.bb" "--outline" file))
        got (rest (str/split-lines (command program "outline" file)))
        lines (map vector (concat want (repeat nil)) (concat got (repeat nil)))
        [wanted found] (first (drop-while (fn [[a b]] (and a (= a b))) lines))]
    (when (or wanted found)
      (println (str "FAILED: " file "\nwanted: " wanted "\ngot:    " found)))
    (= want got)))

(let [files (map #(str "experiments/grammar/" % ".ldoc") ["fe" "parse-lists" "parse-math"])
      same (mapv compare-outlines files)]
  (println (count files) "documents," (count (remove true? same)) "failed")
  (System/exit (if (every? true? same) 0 1)))
