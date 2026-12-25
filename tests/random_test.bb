#!/usr/bin/env bb
(require '[babashka.fs :as fs]
         '[babashka.process :as p]
         '[cheshire.core :as json]
         '[clojure.string :as str])
(load-file "tests/check.bb")

(def seed (parse-long (or (first *command-line-args*) "1")))
(def total (parse-long (or (second *command-line-args*) "600")))
(def random (java.util.Random. seed))

(defn pick [xs] (nth xs (.nextInt random (count xs))))

(defn chance [x] (< (.nextDouble random) x))

(defn some-of [most f] (vec (repeatedly (inc (.nextInt random most)) f)))

(def odd-words
  ["." ".." "=" "==" ";" "|" "\\|" "\\\\" "\\" "`" "`c`" "`a b`" "::" "\\::" "<#" "#>" "<##"
   "##>" "<#b" "<##b" "<#i" "<# " "<#code" "<#fn" "{" "}" "{a b}" "::greet" "https://e.org"
   "-" "+" "\u00e9" "\u2192" "(ref:a)" "<<b>>" "<<" ">>" "\t" "~" "\"" "#"])

(defn prose [depth]
  (str/join " "
    (some-of 5
      #(cond (and (< depth 3) (chance 0.3))
             (let [signs (apply str (repeat (inc (.nextInt random 3)) "#"))
                   tag (pick ["" "b" "i" "code" "eq" "fn" "param" "zz"])]
               (str "<" signs tag " " (prose (inc depth)) " " signs ">"))
             (chance 0.6) (pick ["a" "word" "it" "is" "`c`" "x,"])
             :else (pick odd-words)))))

(def directives
  ["quote" "aside" "note" "tabs" "tab" "tab label=a" "caption" "table" "table name=t"
   "fragment name=f" "footnote a" "contents" "code c" "code c name=x" "code c end=E"
   "code c refs=off" "math" "math name=m" "zz" "code" "date 2026-01-02" "tags a" "draft"
   "figure a.svg" "use f a=\"<#b x #>\"" "use f a=b" "print glossary" "print glossary site"])

(def closers
  ["quote" "aside" "note" "tabs" "tab" "caption" "table" "fragment" "footnote" "contents"
   "code" "math" "E" "code  "])

(defn line []
  (let [some-prose (prose 0)]
    (case (.nextInt random 20)
      (0 1 2) some-prose
      (3 4 5) ""
      6 (str (apply str (repeat (inc (.nextInt random 4)) "=")) " " some-prose)
      7 ".id 3fK9aLm2QxZ8vR1tB7nYc0"
      8 (str "  - " some-prose)
      9 (str "    " some-prose)
      10 (str "      - " some-prose)
      11 (str "  + " some-prose)
      12 (str "  - " some-prose " :: " (prose 0))
      13 (str "; " some-prose)
      (14 15) (str "." (pick directives))
      (16 17) (str ".end " (pick closers))
      18 (str "| " some-prose " | " (prose 0) " |")
      19 (str (apply str (repeat (.nextInt random 8) " ")) (pick ["- " "+ " ""]) some-prose))))

(def top (text "
    | = T
    | .id 3fK9aLm2QxZ8vR1tB7nYc0
    "))

(defn soup []
  (str top "\n" (str/join "\n" (some-of 12 line)) "\n"))

(defn environment [depth]
  (let [inside #(if (and (< depth 3) (chance 0.4))
                  (environment (inc depth))
                  (pick [(text "
                      | Some words here.
                      | More words.") "\nText with `code`.  \n" ""
                         (text "
                             |   - an item
                             |
                             |   -  another") "  - t  ::  d" "\\.x and <##b <#i y #> ##>"]))
        body #(str/join (pick ["\n\n" "\n\n\n"]) (some-of 3 inside))]
    (case (.nextInt random 7)
      0 (str ".quote\n" (body) "\n.end quote")
      1 (str ".aside\n\n" (body) "\n\n\n.end aside")
      2 (text "
          | .caption
          | Words.
          | .end caption
          |
          |
          | .table
          | |a| b |
          | |--|
          | | c |  |
          | .end table")
      3 (text "
          | .code c
          | {prose}
          |
          | {spaces}x{spaces}
          | .end code{spaces}" {:prose (prose 0) :spaces "  "})
      4 (text "
          | .tabs
          | .tab label=x
          | a
          | .end tab
          | .code c
          | .end code
          | .end tabs")
      5 (text "
          |   + one
          |     more
          |
          |     para
          |
          |       - deep
          |
          |   + two")
      6 (str "== Heading\n\n" (body)))))

(defn proper []
  (str top (when (chance 0.3) ".draft\n") (pick ["" "\n" "\n\n"])
       (str/join "\n\n\n" (some-of 5 #(environment 0)))
       (pick ["\n" "" "\n\n"])))

(def samples
  (mapv #(fs/read-all-bytes %) (sort (map str (fs/glob "experiments/grammar" "*.ldoc")))))

(defn slice [^bytes bs from to]
  (java.util.Arrays/copyOfRange bs (int from) (int (min to (count bs)))))

(defn glue [& parts] (byte-array (mapcat seq parts)))

(defn damage [bs]
  (let [at (.nextInt random (count bs))
        [before after] [(slice bs 0 at) (slice bs at (count bs))]
        some-bytes (inc (.nextInt random 30))]
    (case (.nextInt random 4)
      0 (glue before (slice after (min some-bytes (count after)) (count after)))
      1 (glue before (slice after 0 some-bytes) after)
      2 (glue before (byte-array [(unchecked-byte (.nextInt random 256))]) after)
      3 (glue before (.getBytes (str (pick odd-words) (pick ["" "\n" " "])) "UTF-8") after))))

(defn damaged []
  (let [sample (pick samples)
        from (.nextInt random (count sample))
        piece (glue (.getBytes (str top "\n") "UTF-8") (slice sample from (+ from 1500)))]
    (nth (iterate damage piece) (inc (.nextInt random 4)))))

(defn document [i]
  (case (mod i 3) 0 (.getBytes (soup) "UTF-8") 1 (.getBytes (proper) "UTF-8") 2 (damaged)))

(def program (str (fs/absolutize (or (System/getenv "LDOC") "build/ldoc"))))

(def program-bugs (atom []))

(defn ldoc [dir & args]
  (let [{:keys [exit out err]} (apply p/sh {:dir dir} "timeout" "60" program args)]
    (when-not (#{0 1} exit)
      (swap! program-bugs conj (str "ldoc " (first args) " ended with " exit " " err)))
    (when (= "fmt" (first args))
      (swap! program-bugs into (re-seq #".*this is a bug in ldoc.*" err)))
    out))

(defn without-ids [outline]
  (->> (str/split-lines outline)
       (remove #(re-find #"^error .*has no ID" %))
       (map #(str/replace % #" id=\w+$" ""))))

(defn outlines [dir files]
  (into {} (for [part (rest (str/split (apply ldoc dir "outline" files) #"(?m)^=== "))
                 :let [[file outline] (str/split part #"\n" 2)]]
             [file (without-ids outline)])))

(defn json-problems [dir files]
  (for [line (str/split-lines (apply ldoc dir "check" "--json" files))
        :when (not= line "")
        :when (not (try (map? (json/parse-string line)) (catch Exception _ false)))]
    (str "not JSON: " line)))

(defn contents [dir files]
  (mapv #(vec (fs/read-all-bytes (str dir "/" %))) files))

(let [dir (str (fs/create-temp-dir {:prefix "ldoc-random-"}))
      files (mapv #(format "%05d.ldoc" %) (range total))]
  (doseq [[i file] (map-indexed vector files)]
    (fs/write-bytes (str dir "/" file) (document i)))
  (let [batches (partition-all 200 files)
        in-batches (fn [f] (doall (pmap #(f dir %) batches)))
        json (apply concat (in-batches json-problems))
        original (contents dir files)
        before (into {} (in-batches outlines))
        _ (in-batches #(apply ldoc %1 "fmt" %2))
        once (contents dir files)
        after (into {} (in-batches outlines))
        _ (in-batches #(apply ldoc %1 "fmt" %2))
        twice (contents dir files)
        problems (concat @program-bugs json
                   (for [[i file] (map-indexed vector files)
                         :let [problem (cond (nil? (before file)) "has no outline"
                                             (not= (before file) (after file)) "changed its outline"
                                             (not= (once i) (twice i)) "changes when formatted again")]
                         :when problem]
                     (str dir "/" file " " problem)))
        failed (count problems)]
    (run! println (take 20 problems))
    (println total "documents," (count (filter true? (map not= original once))) "of them formatted,"
             failed "failed")
    (when (zero? failed) (fs/delete-tree dir))
    (shutdown-agents)
    (System/exit (if (zero? failed) 0 1))))
