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

(defn text
  "Takes the text to the right of the bars, and replaces each {name} in it."
  [written & [values]]
  (let [[start & lines] (str/split written #"\n" -1)
        line (fn [l] (cond (str/blank? l) ""
                           (re-find #"^ *\|" l) (str/replace l #"^ *\| ?" "")
                           :else (throw (ex-info (str "a line without a bar: " l) {}))))]
    (assert (= "" start) "the text starts on the line after the quote")
    (reduce-kv (fn [t k v] (str/replace t (str "{" (name k) "}") (str v)))
      (str/join "\n" (map line lines)) (or values {}))))
