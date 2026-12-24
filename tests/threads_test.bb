#!/usr/bin/env bb
;; Runs ldoc on the same project with different numbers of threads, and compares everything it writes.
(require '[babashka.fs :as fs] '[babashka.process :as p] '[clojure.string :as str])
(load-file (str (fs/path (fs/parent *file*) ".." "bench" "workload.bb")))

(defn outputs [dir]
  (into (sorted-map)
    (for [f (fs/glob dir "{src,site}/**") :when (fs/regular-file? f)]
      [(str (fs/relativize dir f)) (slurp (fs/file f))])))

(defn build [program dir {:keys [env sources]}]
  (doseq [old ["src" "site" ".ldoc"]] (fs/delete-tree (fs/path dir old)))
  (spit (str (fs/path dir "ldoc.toml"))
    (str "sources = [" (str/join ", " (map pr-str sources)) "]\n"))
  (doseq [command ["tangle" "weave"]]
    (let [{:keys [exit err]} (p/sh {:dir dir :extra-env env} program command)]
      (when-not (zero? exit)
        (println "ldoc" command "failed:" err)
        (System/exit 1))))
  (assoc (outputs dir) "the map" (slurp (str (fs/path dir ".ldoc" "tangle.map")))))

(def ways
  (let [parts ["index.ldoc" "part00" "part01" "part02"]]
    [["one thread" {:sources parts :env {"CINCH_THREADS" "1"}}]
     ["two threads" {:sources parts :env {"CINCH_THREADS" "2"}}]
     ["many threads" {:sources parts :env {"CINCH_THREADS" "16"}}]
     ["many threads, but no parallel loops" {:sources parts :env {"CINCH_THREADS" "16" "LDOC_ONE_THREAD" "all"}}]
     ["the documents in another order" {:sources (reverse parts) :env {"CINCH_THREADS" "16"}}]]))

(let [program (str (fs/absolutize (or (first *command-line-args*) (System/getenv "LDOC") "build/ldoc")))
      dir (str (fs/create-temp-dir {:prefix "ldoc-threads"}))]
  (try
    (write-project dir 250 5000)
    (let [results (doall (for [[what way] ways] [what (build program dir way)]))
          [_ expected] (first results)
          failed (remove (fn [[_ result]] (= result expected)) results)]
      (doseq [[what result] failed
              :let [paths (filter #(not= (get result %) (get expected %))
                            (distinct (concat (keys expected) (keys result))))]]
        (println "FAILED:" what "changes" (count paths) "files, such as" (first paths)))
      (println (str "threads_test: " (count expected) " files, " (count ways) " ways, " (count failed) " failed"))
      (when (or (seq failed) (< (count expected) 500)) (System/exit 1)))
    (finally (fs/delete-tree dir))))
