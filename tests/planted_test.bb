#!/usr/bin/env bb
(require '[babashka.fs :as fs]
         '[babashka.process :as p]
         '[cheshire.core :as json]
         '[clojure.string :as str])
(load-file "tests/check.bb")

(def seed (parse-long (or (first *command-line-args*) "1")))
(def rounds (parse-long (or (second *command-line-args*) "8")))
(def random (java.util.Random. seed))

(defn pick [xs] (nth xs (.nextInt random (count xs))))

(def size 6)

(defn id [i j] (format "3fK9aLm2QxZ8vR1tB7%02d%02d" i j))

(defn path [i] (format "d%d.ldoc" i))

(defn target [i]
  (let [j (.nextInt random size)]
    (pick [(id j 0) (id j 1) (str "d" j) (str "d" j "::t") (str (id j 0) "::one") "::two" "::t"
           "https://example.org" "file:pic.svg"])))

(defn prose [i]
  (str/join " " (repeatedly (inc (.nextInt random 6))
                            #(pick ["Some words." "`code`" (str "<# " (target i) " #>") "<#fn note #>"]))))

(defn use-line [i]
  (let [j (.nextInt random size)]
    (str ".use d" j "::f p=\"" (pick ["words" (str "<# d" j " #>")]) "\"")))

(defn document [i]
  (let [other #(if (< (inc i) size) (str "\n<<d" (inc i) "::" % ">>") "")]
    (str/join "\n"
      (concat
        [(str "= Document " i) (str ".id " (id i 0))]
        (for [j (range size)] (str ".alias d" j " " (id j 0)))
        ["" (prose i) "" "See <#fn note #>." ""
         (str ".code c file=out/" i ".c") "<<one>>" ".end code" ""
         "== Part" (str ".id " (id i 1)) "" (prose i) ""
         ".code c name=one" (str "<<two>>" (other "one")) ".end code" ""
         "=== Deeper" (str ".id " (id i 2)) "" (str "  - " (prose i)) "" (use-line i) ""
         ".code c name=two" (str "x();" (other "two")) ".end code" ""
         ".table name=t" (str "| " (prose i) " |") ".end table" ""
         ".figure pic.svg name=fig" ""
         ".fragment name=f params=p" (str "<#param p #> " (prose i)) ".end fragment" ""
         ".footnote note" "More words." ".end footnote" ""]))))

(defn add [i text] (fn [docs] (update docs i str "\n" text "\n")))

(defn code [i text] (add i (str ".code c file=extra.c\n" text "\n.end code")))

(def mistakes
  {"a link to an unknown ID" (fn [i j] [(add i "<# 0000000000000000000000 #>") i "unknown-id"])
   "a link to an unknown alias" (fn [i j] [(add i "<# nobody #>") i "unknown-alias"])
   "a link to an unknown name" (fn [i j] [(add i (str "<# d" j "::nothing #>")) i "unknown-name"])
   "an alias for an unknown ID"
   (fn [i j] [#(update % i str/replace (str ".alias d" i " " (id i 0)) (str ".alias d" i " " (id 9 9))) i "unknown-id"])
   "a second document with the same ID"
   (fn [i j] [(add i (text "
      | == Copy
      | .id {id}" {:id (id j 0)})) (max i j) "duplicate-id"])
   "a reference to nothing" (fn [i j] [(code i "<<nothing>>") i "unknown-name"])
   "a reference to a table" (fn [i j] [(code i "<<t>>") i "wrong-kind"])
   "a cycle"
   (fn [i j] [#(update % (max i j) str/replace "x();" (text "
      | x();
      | <<d{d}::two>>" {:d (min i j)})) (max i j) "chunk-cycle"])
   "a chunk with two lines in the middle of a line"
   (fn [i j] [(code i (text "
       | f(<<two>>, <<pair>>)
       | .end code
       |
       | .code c name=pair
       | a
       | b")) i "bad-reference"])
   "an unused chunk" (fn [i j] [(add i (text "
       | .code c name=extra
       | .end code")) i "unused-chunk"])
   "a name that is taken" (fn [i j] [(add i (text "
       | .table name=one
       | .end table")) i "duplicate-name"])
   "a file that is written twice"
   (fn [i j] [(add i (text "
      | .code c file=out/{j}.c
      | .end code" {:j j})) (max i j) "duplicate-file"])
   "a file outside of the project" (fn [i j] [(add i (text "
       | .code c file=../x.c
       | .end code")) i "bad-path"])
   "an image that isn't there" (fn [i j] [(add i ".figure none.svg") i "unknown-file"])
   "a missing footnote" (fn [i j] [(add i "<#fn nothing #>") i "unknown-footnote"])
   "an unused footnote" (fn [i j] [(add i (text "
       | .footnote extra
       | Text.
       | .end footnote")) i "unused-footnote"])
   "a missing parameter" (fn [i j] [(add i (str ".use d" j "::f")) i "missing-parameter"])
   "an environment that is left open"
   (fn [i j] [#(update % i str/replace ".end footnote" "") i "unclosed-environment"])
   "a chunk that is left open"
   (fn [i j] [#(update % i str/replace-first ".end code" "") i "skipped-level"])})

(def program (str (fs/absolutize (or (System/getenv "LDOC") "build/ldoc"))))

(defn ldoc [docs & args]
  (let [dir (str (fs/create-temp-dir {:prefix "ldoc-planted-"}))]
    (spit (str dir "/ldoc.toml") "sources = [\".\"]\n")
    (spit (str dir "/pic.svg") "")
    (doseq [[i text] (map-indexed vector docs)] (spit (str dir "/" (path i)) text))
    (let [results (mapv #(apply p/sh {:dir dir} "timeout" "20" program %) args)]
      (fs/delete-tree dir)
      results)))

(defn problems [{:keys [out]}]
  (sort (for [line (str/split-lines out) :when (seq line)
              :let [{:strs [path code]} (json/parse-string line)]]
          [path code])))

(defn clean-round [docs]
  (let [[check one two] (ldoc docs ["check" "--json"] ["dump"] ["dump"])
        dumped (map json/parse-string (str/split-lines (:out one)))
        targets (map #(get % "target") (concat (mapcat #(get % "links") dumped)
                                               (mapcat #(get % "references") (mapcat #(get % "chunks") dumped))))]
    (concat (when-not (= [0 ""] [(:exit check) (:out check)]) [(str "a clean project has problems: " (:out check))])
            (when-not (= (:out one) (:out two)) ["two dumps differ"])
            (when-not (= size (count dumped)) ["the dump has the wrong number of lines"])
            (when-not (every? some? targets) ["the dump has a link without a target"]))))

(defn planted-round [docs what]
  (let [[plant i code] ((mistakes what) (.nextInt random size) (.nextInt random size))
        [check] (ldoc (plant docs) ["check" "--json"])
        found (problems check)]
    (when-not (= [[(path i) code]] found)
      [(str what ": wanted " code " in " (path i) ", got " (pr-str found))])))

(let [projects (vec (repeatedly rounds #(mapv document (range size))))
      failures (doall (mapcat (fn [docs] (concat (clean-round docs) (mapcat #(planted-round docs %) (sort (keys mistakes))))) projects))]
  (run! println (take 20 failures))
  (println rounds "projects," (* rounds (count mistakes)) "planted mistakes," (count failures) "failed")
  (shutdown-agents)
  (System/exit (if (empty? failures) 0 1)))
