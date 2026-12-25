(require '[clojure.string :as str])

(def failures (atom 0))

(defn show [value]
  (cond
    (and (string? value) (str/includes? value "\n"))
    (let [lines (str/split (str/replace value "\r" "\\r") #"\n" -1)]
      (str (str/join "\n" (map #(str "  | " %) (if (= "" (peek lines)) (pop lines) lines)))
           (when-not (= "" (peek lines)) "\n  (without a newline at the end)")))
    (coll? value) (if (empty? value) (str "  " (pr-str value)) (str/join "\n" (map show value)))
    :else (str "  " (pr-str value))))

(defn check [what want got]
  (when-not (= want got)
    (swap! failures inc)
    (println (str "FAILED: " what "\nwanted:\n" (show want) "\ngot:\n" (show got)))))

(defn finish []
  (println (if (zero? @failures) "all checks passed" (str @failures " checks failed")))
  (System/exit (if (zero? @failures) 0 1)))
