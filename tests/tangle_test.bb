#!/usr/bin/env bb
(require '[babashka.fs :as fs]
         '[babashka.process :as p]
         '[clojure.string :as str])
(load-file "tests/check.bb")

(def program (str (fs/absolutize (or (System/getenv "LDOC") "build/ldoc"))))

(def workspace (str (fs/create-temp-dir {:prefix "ldoc-tangle"})))

(defn at [path] (str workspace "/" path))

(defn write-file [path text]
  (fs/create-dirs (fs/parent (at path)))
  (spit (at path) text))

(defn tangle-in [dir & args]
  (let [{:keys [exit out err]} (p/sh (into ["timeout" "20" program "tangle"] args) {:dir (at dir)})]
    [exit out err]))

(def tangle (partial tangle-in "p"))

(defn chunk [settings body]
  (text "
    | .code c {settings}
    | {body}
    | .end code
    |
    " {:settings settings :body body}))

(defn write-document [& chunks]
  (write-file "p/doc/a.ldoc" (str (text "
      | = Title
      | .id 3fK9aLm2QxZ8vR1tB7nYc0
      |
      ") (apply str chunks))))

(defn refused? [path [exit out err]]
  (and (= exit 1) (= out "") (str/includes? err (str "  " path ": "))))

(def main-chunk (chunk "file=src/main.c" "main();"))
(def run-chunk (chunk "file=bin/run mode=755" (text "
    | #!/bin/sh
    | exit 0")))

(write-file "p/ldoc.toml" "sources = [\"doc\"]\n")
(write-document main-chunk run-chunk)

(check "the first run writes the files" [0 (text "
    | wrote src/main.c
    | wrote bin/run
    ") ""] (tangle))
(check "the text" ["main();\n" (text "
    | #!/bin/sh
    | exit 0
    ")] [(slurp (at "p/src/main.c")) (slurp (at "p/bin/run"))])
(check "the mode" "rwxr-xr-x" (fs/posix->str (fs/posix-file-permissions (at "p/bin/run"))))
(check "nothing is left over" #{"main.c"} (set (map fs/file-name (fs/list-dir (at "p/src")))))

(check "the map knows where the text is from" ["R\t1\t1\tdoc/a.ldoc\t5\t0\tsrc/main.c\t1"]
       (filter #(str/starts-with? % "R\t1\t1\t") (str/split-lines (slurp (at "p/.ldoc/tangle.map")))))

(defn times []
  (mapv #(fs/last-modified-time (at %)) ["p/src/main.c" "p/bin/run" "p/.ldoc/manifest"]))

(let [before (times)]
  (check "the second run writes nothing" [0 "" ""] (tangle))
  (check "not even from another directory" [0 "" ""] (tangle-in "p/doc"))
  (check "the files are untouched" before (times)))

(defn where [dir position]
  (let [{:keys [exit out err]} (p/sh ["timeout" "20" program "where" position] {:dir (at dir)})]
    [exit out err]))

(check "where a line is from" [0 "doc/a.ldoc:5:3: line 1 of \"src/main.c\"\n" ""]
       (where "p" "src/main.c:1:3"))
(check "from another directory" [0 "../doc/a.ldoc:5: line 1 of \"src/main.c\"\n" ""]
       (where "p/src" "main.c:1"))
(check "with a full path" [0 "doc/a.ldoc:5: line 1 of \"src/main.c\"\n" ""]
       (where "p" (str (fs/canonicalize (at "p/src/main.c")) ":1")))
(check "where a line went" [0 "../src/main.c:1:3\n" ""] (where "p/doc" "a.ldoc:5:3"))
(check "text isn't tangled" [1 "" "ldoc: nothing is tangled from doc/a.ldoc:1\n"] (where "p" "doc/a.ldoc:1"))
(check "a line that isn't there" [1 "" "ldoc: there is no line 9 in src/main.c\n"] (where "p" "src/main.c:9"))
(check "an unknown file" [1 "" "ldoc: no chunk is tangled to x.c\n"] (where "p" "x.c:9"))
(check "no position" 2 (first (where "p" "src/main.c")))

(defn lint [dir input]
  (let [{:keys [exit out]} (p/sh {:dir (at dir) :in input} "timeout" "20" program "lint")] [exit out]))

(check "files that belong to the project" [0 ""] (lint "p" (text "
    | ldoc.toml
    | doc/a.ldoc
    | src/main.c
    | bin/run
    ")))
(check "files that nothing is tangled to" [1 (text "
    | src/b.c
    | src
    ")] (lint "p" (text "
    | src/b.c
    | src/main.c
    | src
    ")))
(check "zero bytes, and another directory" [1 (text "
    | b
    | c.c
    ")] (lint "p/src" "main.c\u0000b\nc.c\u0000../ldoc.toml\u0000"))

(write-document (chunk "file=src/main.c" "other();") run-chunk)
(check "a file that is too old" [0 true]
       (let [[exit _ err] (where "p" "src/main.c:1")] [exit (str/includes? err "Run \"ldoc tangle\" first")]))
(let [before (times)]
  (check "only the file that changed is written" [0 "wrote src/main.c\n" ""] (tangle))
  (check "the other file is untouched" (nth before 1) (nth (times) 1)))

(fs/set-posix-file-permissions (at "p/bin/run") "rw-r--r--")
(check "the mode is restored" [[0 "wrote bin/run\n" ""] "rwxr-xr-x"]
       [(tangle) (fs/posix->str (fs/posix-file-permissions (at "p/bin/run")))])

(write-file "p/src/main.c" "by hand();\n")
(write-document main-chunk (chunk "file=bin/run mode=755" (text "
    | #!/bin/sh
    | exit 1")))
(check "a file that was edited by hand" true (refused? "src/main.c" (tangle)))
(check "it is still there" "by hand();\n" (slurp (at "p/src/main.c")))
(check "and nothing else was written" (text "
    | #!/bin/sh
    | exit 0
    ") (slurp (at "p/bin/run")))
(check "--force overwrites it" [0 (text "
    | wrote src/main.c
    | wrote bin/run
    ") ""] (tangle "--force"))

(write-file "p/src/main.c" "changed();\n")
(write-document (chunk "file=src/main.c" "changed();") run-chunk)
(check "the same edit in the document and in the file" [0 "wrote bin/run\n" ""] (tangle))

(write-document run-chunk)
(write-file "p/src/main.c" "by hand();\n")
(check "a file without a chunk that was edited by hand" true (refused? "src/main.c" (tangle)))
(write-file "p/src/main.c" "changed();\n")
(check "a file without a chunk is deleted" [[0 "deleted src/main.c\n" ""] false]
       [(tangle) (fs/exists? (at "p/src/main.c"))])

(write-file "p/src/main.c" "not ours();\n")
(write-document main-chunk run-chunk)
(check "a file that ldoc didn't write" true (refused? "src/main.c" (tangle)))
(write-file "p/src/main.c" "main();\n")
(check "a file that ldoc didn't write, but that is the same" [0 "" ""] (tangle))
(fs/delete-tree (at "p/.ldoc"))
(check "the manifest is gone" [0 "" ""] (tangle))
(check "it is there again" true (fs/exists? (at "p/.ldoc/manifest")))

(write-document (chunk "file=src/main.c" "<<nothing>>") (chunk "file=new.c" "x"))
(let [[exit _ err] (tangle)]
  (check "a project with an error" [1 true false]
         [exit (str/includes? err "error[unknown-name]") (fs/exists? (at "p/new.c"))]))
(write-document main-chunk run-chunk (chunk "name=extra" "x"))
(check "warnings aren't shown" [0 "" ""] (tangle))
(write-document main-chunk run-chunk "<# file:../src/main.c #> <# file:../src #> <# file:gone.c #>\n")
(fs/delete-tree (at "p/src"))
(check "links to files don't matter" [0 "wrote src/main.c\n" ""] (tangle))
(fs/delete-tree (at "p/src"))
(check "ldoc check knows which files will be tangled" 1
       (count (re-seq #"error\[unknown-file\]" (:out (p/sh [program "check"] {:dir (at "p")})))))
(tangle)
(check "there is no way to tangle a single file" 2 (first (tangle "doc/a.ldoc")))

(write-file "outside/x.c" "x\n")
(fs/create-sym-link (at "p/link") (at "outside"))
(write-document main-chunk run-chunk (chunk "file=link/deep/y.c" "y"))
(check "a link to a directory outside of the project" [true false]
       [(refused? "link/deep/y.c" (tangle)) (fs/exists? (at "outside/deep"))])
(write-document main-chunk run-chunk (chunk "file=link/x.c mode=755" "x"))
(check "not even its permissions are changed" [true false]
       [(refused? "link/x.c" (tangle)) (fs/executable? (at "outside/x.c"))])

(write-document main-chunk run-chunk (chunk "file=moved/z.c" "z"))
(tangle)
(fs/move (at "p/moved") (at "outside/moved"))
(fs/create-sym-link (at "p/moved") (at "outside/moved"))
(write-document main-chunk run-chunk)
(check "a file that moved out of the project isn't deleted" [[0 "" ""] true]
       [(tangle "--force") (fs/exists? (at "outside/moved/z.c"))])

(fs/create-sym-link (at "p/x.c") (at "outside/x.c"))
(write-document main-chunk run-chunk (chunk "file=x.c" "y"))
(check "a link in the place of a file" true (refused? "x.c" (tangle)))
(check "--force replaces the link, and not what it leads to" [[0 "wrote x.c\n" ""] "x\n" "y\n"]
       [(tangle "--force") (slurp (at "outside/x.c")) (slurp (at "p/x.c"))])

(write-document main-chunk run-chunk (chunk "file=doc" "x"))
(check "a directory in the place of a file" [true true]
       [(refused? "doc" (tangle)) (refused? "doc" (tangle "--force"))])

(write-document main-chunk run-chunk (chunk "file=x.c/y.c" "y"))
(check "a file becomes a directory" [0 (text "
    | wrote x.c/y.c
    | deleted x.c
    ") ""] (tangle))

(fs/delete-tree workspace)
(finish)
