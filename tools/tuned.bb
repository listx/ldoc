#!/usr/bin/env bb
;; Usage: bb tools/tuned.bb PROGRAM [LINK-FLAG...]
(require '[babashka.fs :as fs]
         '[babashka.process :as p]
         '[clojure.string :as str])

(def program (str (fs/absolutize (first *command-line-args*))))
(def link-flags (str/join " " (rest *command-line-args*)))
(def work (str (fs/create-temp-dir {:prefix "ldoc-tuned"})))

(defn build [out flags link-flags]
  (p/shell {:extra-env {"CINCH_BASE_ARTIFACT" "0"
                        "CINCH_NO_QUERY_CACHE" "1"
                        "CINCH_CLANG" (str (fs/absolutize "tools/clang.bb"))
                        "LDOC_CLANG_FLAGS" flags
                        "LDOC_LINK_FLAGS" link-flags}}
           (or (System/getenv "CINCH") "cinch") "build" "--opt-level" "3" "src/main.cinch" "-o" out))

(defn sample [counting]
  (let [project (str work "/project")]
    (p/shell "bb" "bench/workload.bb" project "300" "5")
    (doseq [command ["tangle" "weave" "weave" "check" "fmt"]]
      (p/shell {:dir project :out :string :extra-env {"CINCH_THREADS" "1"}} counting command))))

(let [counting (str work "/counting")
      profile (str work "/ldoc.profdata")]
  (build counting (str "-fprofile-generate=" work "/counts") "")
  (sample counting)
  (p/shell "llvm-profdata" "merge" "-o" profile (str work "/counts"))
  (fs/create-dirs (fs/parent program))
  (build program (str "-fprofile-use=" profile) link-flags))
(fs/delete-tree work)
