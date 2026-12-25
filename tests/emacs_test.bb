#!/usr/bin/env bb
(require '[babashka.fs :as fs]
         '[babashka.process :as p]
         '[clojure.string :as str])

(def program (str (fs/absolutize (or (System/getenv "LDOC") "build/ldoc"))))

(if-not (fs/which "emacs")
  (println "skipped, because there is no Emacs here")
  (let [{:keys [exit err]} (p/sh {:extra-env {"LDOC" program}}
                                 "emacs -Q --batch -L emacs -l tests/ldoc-mode-tests.el -f ert-run-tests-batch-and-exit")]
    (println err)
    (println (or (re-find #"Ran \d+ tests.*" err) "Emacs didn't run the tests"))
    (System/exit exit)))
