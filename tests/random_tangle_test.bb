#!/usr/bin/env bb
(require '[babashka.fs :as fs]
         '[babashka.process :as p]
         '[clojure.string :as str])
(load-file "tests/check.bb")

(def seed (parse-long (or (first *command-line-args*) "1")))
(def total (parse-long (or (second *command-line-args*) "12")))
(def random (java.util.Random. seed))

(defn chance [x] (< (.nextDouble random) x))
(defn pick [xs] (nth xs (.nextInt random (count xs))))

(defn expand [chunks n]
  (let [lines (:lines (chunks n))
        ends-with-use? (fn [{:keys [tokens label]}] (and (number? (peek tokens)) (not= label :comment)))
        expand-line
        (fn [{:keys [tokens]}]
          (let [prefix (apply str (take-while string? tokens))]
            (reduce (fn [out token]
                      (let [[one & more] (if (string? token) [token] (expand chunks token))]
                        (into (conj (pop out) (str (peek out) one)) (map #(str prefix %) more))))
                    [""] tokens)))]
    (vec (mapcat (fn [line following]
                   (cond-> (expand-line line)
                     (and following (ends-with-use? line) (ends-with-use? following)) (conj "")))
                 lines (concat (rest lines) [nil])))))

(defn tangled [chunks]
  (into {} (for [[n {:keys [file]}] chunks :when file]
             [file (apply str (map #(str (str/trimr %) "\n") (expand chunks n)))])))

(def words (atom 0))
(defn word [] (str "w" (swap! words inc)))

(defn make-line [chunks later]
  (let [short-ones (filter #(< (count (expand chunks %)) 2) later)
        prefix (pick ["" "  " "\t" "// " "    # " (str (word) "(") (str "\u00e9 " (word) " ")])
        tokens (cond (chance 0.1) []
                     (or (empty? later) (chance 0.5)) [(str (pick ["" "  "]) (word))]
                     :else (cond-> (if (= prefix "") [(pick later)] [prefix (pick later)])
                             (and (seq short-ones) (chance 0.3)) (conj ", " (pick short-ones))
                             (chance 0.3) (conj (str "; " (word)))))]
    {:tokens tokens :label (when (chance 0.15) (pick [:comment :bare]))}))

(defn make-chunk [chunks n size]
  {:document (.nextInt random 3)
   :file (when (or (< n 2) (chance 0.3)) (str (pick ["src/" "src/deep/" ""]) "f" n ".txt"))
   :lines (vec (repeatedly (.nextInt random 6) #(make-line chunks (range (inc n) size))))})

(defn make-chunks []
  (let [size (+ 3 (.nextInt random 10))]
    (reduce #(assoc %1 %2 (make-chunk %1 %2 size)) {} (reverse (range size)))))

(defn change [chunks]
  (let [size (count chunks) n (.nextInt random size)
        changed (assoc chunks n (make-chunk chunks n size))
        valid? (every? (fn [[_ {:keys [lines]}]]
                         (every? #(every? (fn [m] (< (count (expand changed m)) 2)) (rest (filter number? (:tokens %)))) lines))
                       changed)]
    (if valid? changed chunks)))

(defn id [d] (format "3fK9aLm2QxZ8vR1tB7nYc%d" d))

(defn show-line [chunks n i {:keys [tokens label]}]
  (str (apply str (for [token tokens]
                    (if (string? token) token (str "<<d" (:document (chunks token)) "::c" token ">>"))))
       (case label :comment (str " // (ref:l" n "-" i ")") :bare (str "(ref:l" n "-" i ")") nil "")))

(defn show-document [chunks d]
  (str "= Document " d "\n.id " (id d) "\n"
       (apply str (for [other (range 3)] (str ".alias d" other " " (id other) "\n")))
       (apply str (for [[n {:keys [document file lines]}] (sort-by key chunks) :when (= document d)]
                    (str (text "
                      |
                      | Some words about it.
                      |
                      | .code c name=c{n}{file}
                      " {:n n :file (when file (str " file=" file))})
                         (apply str (map-indexed (fn [i line] (str (show-line chunks n i line) "\n")) lines))
                         ".end code\n")))))

(def program (str (fs/absolutize (or (System/getenv "LDOC") "build/ldoc"))))

(def workspace (str (fs/create-temp-dir {:prefix "ldoc-random-tangle-"})))

(defn check [what want got]
  (when-not (= want got)
    (swap! failures inc)
    (when (< @failures 6)
      (println (str "FAILED: " what "\nwanted:\n" (show want) "\ngot:\n" (show got))))))

(defn ldoc [dir input & args]
  (let [{:keys [exit out err]} (apply p/sh {:dir dir :in input} "timeout" "20" program args)]
    [exit out err]))

(defn files-in [dir]
  (into {} (for [f (fs/glob dir "**.txt")] [(str (fs/relativize dir f)) (slurp (str f))])))

(defn places [files]
  (into {} (for [[file text] files
                 [i line] (map-indexed vector (str/split-lines text))
                 :let [m (re-matcher #"w\d+" line)]
                 found (take-while some? (repeatedly #(when (.find m) [(.group m) (inc (.start m))])))]
             [(str file ":" (inc i) ":" (second found)) (first found)])))

(defn check-places [dir what documents want]
  (let [from (into {} (map (fn [[at w]] [w at]) (places documents)))
        queries (sort (places want))
        [_ out _] (ldoc dir (apply str (map #(str (first %) "\n") queries)) "map")]
    (check (str what ", the map") (mapv #(from (second %)) queries) (if (= out "") [] (str/split-lines out)))))

(defn check-step [dir what old chunks]
  (let [want (tangled chunks)
        documents (into {} (for [d (range 3)] [(str "d" d ".ldoc") (show-document chunks d)]))
        _ (doseq [[file text] documents] (spit (str dir "/" file) text))
        victim (when (and (seq old) (chance 0.3)) (key (pick (vec old))))]
    (when (and victim (not= (old victim) (want victim)))
      (spit (str dir "/" victim) "by hand")
      (check (str what ", a file that was edited") [1 ""] (take 2 (ldoc dir "" "tangle")))
      (check (str what ", nothing was written") (assoc old victim "by hand") (files-in dir))
      (spit (str dir "/" victim) (old victim)))
    (let [[exit out err] (ldoc dir "" "tangle")]
      (check (str what ", the exit status") [0 ""] [exit err])
      (check (str what ", the report")
             (set (concat (for [[f text] want :when (not= text (old f))] (str "wrote " f))
                          (for [f (keys old) :when (not (want f))] (str "deleted " f))))
             (set (remove #{""} (str/split-lines out)))))
    (check (str what ", the files") want (files-in dir))
    (check (str what ", the second run") [0 "" ""] (ldoc dir "" "tangle"))
    (check-places dir what documents want)
    want))

(defn check-project [[i steps]]
  (let [dir (str workspace "/" i)]
    (fs/create-dirs dir)
    (spit (str dir "/ldoc.toml") "")
    (reduce (fn [old [k chunks]] (check-step dir (str "project " i ", step " k) old chunks))
            {} (map-indexed vector steps))))

(let [projects (vec (for [i (range total)] [i (vec (take 5 (iterate change (make-chunks))))]))
      word-count (reduce + (map #(count (re-seq #"w\d+" %)) (mapcat #(vals (tangled (peek (second %)))) projects)))]
  (run! check-project projects)
  (println total "projects," word-count "words at the end," @failures "failed")
  (when (zero? @failures) (fs/delete-tree workspace))
  (shutdown-agents)
  (System/exit (if (zero? @failures) 0 1)))
