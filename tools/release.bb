#!/usr/bin/env bb
(require '[babashka.fs :as fs]
         '[babashka.process :as p]
         '[clojure.string :as str])

(def version (second (re-find #"(?m)^version = \"(.*)\"" (slurp "package.toml"))))
(def folder "build/release")
(def program (str folder "/ldoc"))
(def archive (str "ldoc-" version "-linux-x86_64.tar.gz"))

(defn run [options & args] (:out (p/shell (merge {:out :string} options) (str/join " " args))))

(defn must [what ok]
  (when-not ok
    (println "ldoc release:" what)
    (System/exit 1)))

(fs/delete-tree folder)
(fs/create-dirs folder)
(run {:extra-env {"CINCH_BASE_ARTIFACT" "0" "CINCH_CLANG" (str (fs/absolutize "tools/static-clang.bb"))}}
     (or (System/getenv "CINCH") "cinch") "build --opt-level 3 src/main.cinch -o" program)

(must "the program still needs other files" (not (str/includes? (run {} "readelf -l" program) "INTERP")))
(must "the version is wrong" (= (str "ldoc " version "\n") (run {} program "--version")))
(must "it finds mistakes in our own documents" (= "" (run {} program "check")))

(run {:dir folder} "tar --sort=name --mtime=@0 --owner=0 --group=0 --numeric-owner -czf" archive "ldoc")
(spit (str folder "/" archive ".sha256") (run {:dir folder} "sha256sum" archive))
(println "wrote" (str folder "/" archive))
