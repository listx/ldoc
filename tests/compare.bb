#!/usr/bin/env bb
(ns soup
  (:require [babashka.fs :as fs]
            [clojure.string :as str]))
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

(ns planted
  (:require [clojure.string :as str]))
(load-file "tests/check.bb")

(def random (java.util.Random. soup/seed))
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

(ns tangling)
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

(ns compare
  (:require [babashka.fs :as fs]
            [babashka.process :as p]
            [clojure.string :as str]))

(def rounds (parse-long (or (second *command-line-args*) "10")))

(def programs
  (let [one (or (System/getenv "LDOC") "build/ldoc")]
    (mapv #(str (fs/absolutize %)) [one (or (System/getenv "OTHER") one)])))

(defn run [program dir command]
  (let [{:keys [exit out err]} (apply p/sh {:dir dir :out :bytes :err :bytes} "timeout" "60" program command)]
    {:exit exit :out (vec out) :err (vec err)}))

(defn comparable [file bytes]
  (let [text #(String. bytes "ISO-8859-1")]
    (cond (str/ends-with? file "manifest") (map #(let [[digest size _ path] (str/split % #"\t")] [digest size path]) (str/split-lines (text)))
          (str/ends-with? file ".ldoc") (str/replace (text) #"(?m)^\.id [0-9A-Za-z]{22}$" ".id")
          :else (text))))

(defn files-in [dir]
  (into {} (for [f (fs/glob dir "**" {:hidden true}) :when (fs/regular-file? f)
                 :let [path (str (fs/relativize dir f))]]
             [path [(fs/posix->str (fs/posix-file-permissions f)) (comparable path (fs/read-all-bytes f))]])))

(defn difference [{:keys [name steps commands]}]
  (let [root (str (fs/create-temp-dir {:prefix "ldoc-compare-"}))
        dirs (mapv #(str root "/" %) ["one" "two"])
        found (first
                (for [_ [(doseq [dir dirs] (fs/create-dirs dir) (spit (str dir "/ldoc.toml") ""))]
                      files steps
                      _ [(doseq [dir dirs [path text] files]
                           (fs/write-bytes (str dir "/" path) (if (string? text) (.getBytes ^String text "UTF-8") text)))]
                      command commands
                      :let [[one two] (map #(run %1 %2 command) programs dirs)
                            [here there] (map files-in dirs)
                            wrong (first (concat (filter #(not= (one %) (two %)) [:exit :out :err])
                                                 (filter #(not= (here %) (there %)) (sort (set (concat (keys here) (keys there)))))))]
                      :when wrong]
                  (str name ", ldoc " (str/join " " command) ": " wrong " differs, see " root)))]
    (when-not found (fs/delete-tree root))
    found))

(def every-command
  [["check"] ["check" "--json"] ["dump"] ["fmt" "--check"] ["tangle"] ["tangle"] ["weave"] ["weave"] ["fmt"]])

(defn soup-project []
  (let [files (into {} (for [i (range 12)] [(str "s" i ".ldoc") (soup/document i)]))]
    {:name "random text" :steps [files] :commands (cons (into ["outline"] (sort (keys files))) every-command)}))

(defn planted-project [what]
  (let [docs (mapv planted/document (range planted/size))
        [plant] (when what ((planted/mistakes what) (.nextInt planted/random planted/size) (.nextInt planted/random planted/size)))
        files (map-indexed (fn [i text] [(planted/path i) text]) (if plant (plant docs) docs))]
    {:name (or what "a clean project") :steps [(into {"pic.svg" ""} files)] :commands every-command}))

(defn tangling-project []
  {:name "random chunks"
   :steps (for [chunks (take 4 (iterate tangling/change (tangling/make-chunks)))]
            (into {} (for [d (range 3)] [(str "d" d ".ldoc") (tangling/show-document chunks d)])))
   :commands every-command})

(defn projects []
  (concat [(soup-project) (planted-project nil) (tangling-project)]
          (map planted-project (sort (keys planted/mistakes)))))

(let [all (vec (mapcat (fn [_] (projects)) (range rounds)))
      pool (java.util.concurrent.Executors/newFixedThreadPool 8)
      found (vec (keep deref (.invokeAll pool (mapv (fn [project] #(difference project)) all))))]
  (.shutdown pool)
  (run! println (take 20 found))
  (println (count all) "projects," (count found) "with differences")
  (System/exit (if (empty? found) 0 1)))
