#!/usr/bin/env bb
(require '[babashka.fs :as fs]
         '[babashka.process :as p]
         '[clojure.string :as str])

(def program (str (fs/absolutize (or (System/getenv "LDOC") "build/ldoc"))))

(defn chunks [lines]
  (when-let [[start & more] (seq (drop-while #(not (str/starts-with? % ".code ")) lines))]
    (let [end (str ".end " (or (second (re-find #" end=(\S+)" start)) "code"))
          [body others] (split-with #(not= % end) more)]
      (cons {:start start :body body} (chunks others)))))

(defn commands [body]
  (when-let [[command & more] (seq body)]
    (let [[output others] (split-with #(not (str/starts-with? % "$ ")) more)]
      (cons [(subs command 2) (str/join "\n" output)] (commands others)))))

(defn without-hash [s] (str/replace s #"(style|script)-[0-9a-f]+" "$1"))

(defn run-command [dir command]
  (let [path (str (fs/path dir "bin") ":" (System/getenv "PATH"))]
    (str/trim-newline (:out (p/sh {:dir (fs/path dir "project") :err :out :extra-env {"PATH" path}} "sh" "-c" command)))))

(defn check-chunk [dir {:keys [start body]}]
  (if-let [[_ path] (re-find #" name=\"write (\S+)[^\"]*\"" start)]
    (spit (str (fs/path dir "project" path)) (str (str/join "\n" body) "\n"))
    (when (str/starts-with? start ".code console")
      (for [[command wanted] (commands body)
            :let [got (run-command dir command)]]
        (if (= (without-hash (str/trim-newline wanted)) (without-hash got))
          :ok
          (println (str "FAILED: " command "\nwanted:\n" wanted "\ngot:\n" got)))))))

(let [dir (str (fs/create-temp-dir {:prefix "ldoc-manual"}))]
  (fs/create-dirs (fs/path dir "bin"))
  (fs/create-dirs (fs/path dir "project"))
  (fs/create-sym-link (fs/path dir "bin" "ldoc") program)
  (let [results (doall (mapcat #(doall (check-chunk dir %)) (chunks (str/split-lines (slurp "ldoc-manual.ldoc")))))]
    (fs/delete-tree dir)
    (println (count results) "commands," (count (remove #{:ok} results)) "failed")
    (System/exit (if (and (seq results) (every? #{:ok} results)) 0 1))))
