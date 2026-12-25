#!/usr/bin/env bb
(require '[babashka.fs :as fs] '[babashka.process :as p])
(load-file (str (fs/path (fs/parent *file*) ".." "bench" "kinds.bb")))

(let [program (str (fs/absolutize (or (System/getenv "LDOC") "build/ldoc")))
      workspace (str (fs/create-temp-dir {:prefix "ldoc-kinds"}))
      failed (doall
               (for [kind kinds
                     :let [dir (str (fs/path workspace (:name kind)))
                           _ (write-kind dir 5 (assoc kind :size 3000))
                           {:keys [exit out err]} (p/sh {:dir dir} program "check")]
                     :when (not= [0 "" ""] [exit out err])]
                 (println "FAILED:" (:name kind) out err)))]
  (fs/delete-tree workspace)
  (println (count kinds) "kinds," (count failed) "failed")
  (System/exit (if (empty? failed) 0 1)))
