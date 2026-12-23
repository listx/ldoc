#!/usr/bin/env bb
(require '[babashka.fs :as fs]
         '[babashka.process :as p]
         '[clojure.string :as str])

(def program (str (fs/absolutize "build/ldoc")))

(def workspace (str (fs/create-temp-dir {:prefix "ldoc-test"})))

(def failures (atom 0))

(defn ldoc [& args]
  (p/sh (into ["timeout" "20" program] args) {:dir workspace}))

(defn check [what want got]
  (when-not (= want got)
    (swap! failures inc)
    (println "FAILED:" what "\nwanted:" (pr-str want) "\ngot:   " (pr-str got))))

(let [{:keys [exit out]} (ldoc)]
  (check "without a command, the exit status is 2" 2 exit)
  (check "without a command, it shows the usage" true (str/starts-with? out "usage: ldoc")))

(fs/delete-tree workspace)
(println (if (zero? @failures) "all checks passed" (str @failures " checks failed")))
(System/exit (if (zero? @failures) 0 1))
