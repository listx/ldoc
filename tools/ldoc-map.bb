#!/usr/bin/env bb
(require '[babashka.fs :as fs]
         '[clojure.string :as str])

(def root (->> (iterate fs/parent (fs/canonicalize "."))
               (take-while some?)
               (filter #(fs/exists? (fs/path % "ldoc.toml")))
               first))

(defn number [text] (parse-long text))

(defn read-record [line]
  (let [[kind first-line extent document at shift] (str/split line #"\t")]
    {:cell (= kind "C") :first (number first-line) :extent (number extent)
     :document document :line (number at) :shift (number shift)}))

(defn read-map [lines]
  (into {} (for [[[head] records] (partition 2 (partition-by #(str/starts-with? % "F\t") lines))
                 :let [[_ path digest] (str/split head #"\t")]]
             [path {:digest digest :records (map read-record records)}])))

(def files
  (let [file (some-> root (fs/path ".ldoc/tangle.map"))
        [header & lines] (when (and file (fs/exists? file)) (str/split-lines (slurp (str file))))]
    (if (= header "ldoc-map 1")
      (read-map lines)
      (binding [*out* *err*] (println "ldoc-map: there is no .ldoc/tangle.map") {}))))

(defn fingerprint [file]
  (let [bytes (.digest (java.security.MessageDigest/getInstance "SHA-256") (fs/read-all-bytes file))]
    (apply str (map #(format "%02x" %) bytes))))

(def trusted
  (memoize
   (fn [path]
     (let [file (fs/path root path)]
       (or (and (fs/exists? file) (= (fingerprint file) (:digest (files path))))
           (binding [*out* *err*]
             (println (str "ldoc-map: " path " was changed after ldoc wrote it")))
           false)))))

(defn home-of [path]
  (let [full (fs/normalize (fs/absolutize path))]
    (when (and root (fs/starts-with? full root))
      (str (fs/relativize root full)))))

(defn origin [path line column]
  (let [home (home-of path) {:keys [records]} (files home)
        cell (when column
               (last (filter #(and (:cell %) (= line (:first %)) (<= (:extent %) column)) records)))
        run (first (filter #(and (not (:cell %)) (< -1 (- line (:first %)) (:extent %))) records))
        {:keys [document shift] :as found} (or cell run)]
    (when (and found (trusted home))
      [(str (fs/relativize (fs/canonicalize ".") (fs/path root document)))
       (str (if cell (:line cell) (+ (:line run) (- line (:first run))))
            (when column (str ":" (max 1 (- column shift)))))])))

(def anywhere #"([^\s:\"'`()\[\]{}<>,;|]+):(?:(\d+)(?::(\d+))?| (\d+):(\d+))")

(defn translate-one [[whole path line column line-2 column-2]]
  (let [[document place] (origin path (number (or line line-2)) (some-> (or column column-2) number))]
    (cond (nil? document) whole
          line (str document ":" place)
          :else (str document ": " place))))

(defn translate [text]
  (if-let [[_ before line column between path] (re-matches #"([^:]*: )(\d+):(\d+)(.*\(in )([^()]*)\)" text)]
    (if-let [[document place] (origin path (number line) (number column))]
      (str before place between document ")")
      text)
    (str/replace text anywhere translate-one)))

(doseq [line (line-seq (java.io.BufferedReader. *in*))]
  (println (translate line)))
