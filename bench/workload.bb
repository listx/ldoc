#!/usr/bin/env bb
;; Usage: bb bench/workload.bb DIR DOCUMENTS KILOBYTES
(require '[babashka.fs :as fs] '[clojure.string :as str])

(defn id
  "An ID that only depends on the two numbers."
  [document section]
  (let [digits "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz"]
    (loop [n (+ (* 1000003 document) section 1), out ""]
      (if (= 22 (count out)) out
        (recur (quot n 62) (str (nth digits (mod n 62)) out))))))

(def words
  (str/split "the parser reads a document from its start to its end and hands the events that it finds to the next pass which turns them into a page with links and tables" #" "))

(defn section [documents d s]
  (let [other (mod (+ (* 7919 d) (* 31 s) 17) documents)
        sentence (fn [k] (str "This is sentence " k ", and "
                           (str/join " " (take 14 (drop (mod (+ d s k) 16) words))) ".\n"))
        line (fn [k] (str "    n = n * " (+ 3 k) " + " (mod (+ d s) 97) " < 7 ? n : n - 1;\n"))]
    (str "== Section " s " of document " d "\n.id " (id d s) "\n\n"
         (str/join (map sentence (range 6)))
         "\nWe explain the rest in <# " (id other 0) " document " other " #>, "
         "where <#b the bold part #> and `some code` are.\n\n"
         "  - an item about " (nth words (mod s 30)) "\n\n"
         "  - another item with `f" s "`\n\n"
         ".code c name=f:part" s "\nint part" s "(int n) {\n"
         (str/join (map line (range 8)))
         "    return n;\n}\n" ".end code\n\n")))

(defn document [documents size d]
  (let [sections (loop [s 1, out [], n 0]
                   (if (and (seq out) (> n (- size 700))) out
                     (let [text (section documents d s)]
                       (recur (inc s) (conj out text) (+ n (count text))))))
        uses (map #(str "<<f:part" % ">>\n") (range 1 (inc (count sections))))]
    (str "= Document " d "\n.id " (id d 0) "\n\nAn introduction to document " d ".\n\n"
         ".code c name=file file=src/" (quot d 100) "/doc" d ".c\n" (str/join uses)
         ".end code\n\n"
         (str/join sections))))

(defn contents [title id files]
  (str "= " title "\n.id " id "\n\n.contents\n" (str/join (map #(str % "\n") files)) ".end contents\n"))

(defn write-project [dir documents size & [make-document]]
  (when (and (fs/exists? dir) (seq (fs/list-dir dir)))
    (println dir "is not empty")
    (System/exit 1))
  (let [parts (partition-all 100 (range documents))
        name (fn [d] (format "doc%05d.ldoc" d))
        part (fn [p] (format "part%02d" p))]
    (fs/create-dirs dir)
    (doseq [[p ds] (map-indexed vector parts)]
      (fs/create-dirs (fs/path dir (part p)))
      (spit (str (fs/path dir (part p) "index.ldoc"))
        (contents (str "Part " p) (id (+ 1000000 p) 0) (map name ds)))
      (doseq [d ds]
        (spit (str (fs/path dir (part p) (name d))) ((or make-document document) documents size d))))
    (spit (str (fs/path dir "index.ldoc"))
      (contents "Synthetic site" (id 2000000 0) (map #(str (part %) "/index.ldoc") (range (count parts)))))
    (spit (str (fs/path dir "ldoc.toml")) "name = \"Synthetic\"\n")))

(when (= *file* (System/getProperty "babashka.file"))
  (let [[dir documents kilobytes] *command-line-args*]
    (write-project dir (parse-long documents) (* 1000 (parse-long kilobytes)))))
