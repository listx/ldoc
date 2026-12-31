#!/usr/bin/env bb
(require '[babashka.fs :as fs]
         '[babashka.process :as p]
         '[clojure.string :as str])

(defn tangled-files [dir]
  (for [f (fs/glob dir "**" {:hidden true})
        :let [path (str (fs/relativize dir f))]
        :when (and (fs/regular-file? f)
                   (not (str/ends-with? path ".ldoc"))
                   (not (str/starts-with? path ".ldoc/")))]
    path))

(defn same? [a b]
  (and (fs/exists? b)
       (= (seq (fs/read-all-bytes a)) (seq (fs/read-all-bytes b)))
       (= (fs/executable? a) (fs/executable? b))))

(let [dir (str (fs/create-temp-dir {:prefix "ldoc-self"}))
      ldoc (str (fs/absolutize (or (System/getenv "LDOC") "build/ldoc")))]
  (doseq [f (cons "ldoc.toml" (map str (fs/glob "." "**.ldoc")))
          :when (and (fs/regular-file? f) (not (str/starts-with? f "build/")))]
    (fs/create-dirs (fs/parent (fs/path dir f)))
    (fs/copy f (fs/path dir f)))
  (let [{:keys [exit err]} (p/sh {:dir dir} ldoc "tangle")
        files (tangled-files dir)
        wrong (remove #(same? (str dir "/" %) %) files)]
    (doseq [f wrong] (println "FAILED:" f "is different"))
    (println err)
    (fs/delete-tree dir)
    (println (count files) "files," (count wrong) "failed")
    (System/exit (if (and (zero? exit) (< 50 (count files)) (empty? wrong)) 0 1))))
