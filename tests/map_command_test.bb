#!/usr/bin/env bb
(require '[babashka.fs :as fs]
         '[babashka.process :as p]
         '[clojure.string :as str])
(load-file "tests/check.bb")

(def program (str (fs/absolutize (or (System/getenv "LDOC") "build/ldoc"))))

(def script (str (fs/absolutize "tools/ldoc-map.bb")))

(def workspace (str (fs/create-temp-dir {:prefix "ldoc-map"})))

(defn at [path] (str workspace "/" path))

(defn write-file [path text]
  (fs/create-dirs (fs/parent (at path)))
  (spit (at path) text))

(defn run [dir input & command]
  (let [{:keys [out err]} (apply p/sh {:dir (at dir) :in input} "timeout" "20" command)]
    [out (count (str/split-lines err))  (first (str/split-lines err))]))

(defn both [what dir input want warnings]
  (doseq [command [[program "map"] ["bb" script]]
          :let [[out n err] (apply run dir input command)]]
    (check (str what ", " (last command)) [want warnings] [out (if (= err "") 0 n)])))

(write-file "p/ldoc.toml" "")
(write-file "p/doc/a.ldoc" (text "
    | = Title
    | .id 3fK9aLm2QxZ8vR1tB7nYc0
    |
    | .code c file=src/x.c
    | int x;
    |   <<greet>>
    | call(<<args>>, 3);
    | .end code
    |
    | .code c name=greet
    | if (y)
    |   z();
    | .end code
    |
    | .code c name=args
    | 1 + 2
    | .end code
    |
    | .code c file=src/y.c
    | int y;
    | .end code
    "))

(both "without a map" "p" "src/x.c:1:1: x\n" "src/x.c:1:1: x\n" 1)
(p/sh {:dir (at "p")} program "tangle")

(def messages
  (text "
      | src/x.c:3:5: error: no z
      |   --> src/x.c:4:8
      | src/x.c:1: and (src/x.c:4:1)
      | cinch: src/x.c: 4:13: expected
      | cinch: 3:5: bad (it) (in src/x.c)
      | cinch: 3:5: bad (in src/z.c)
      | src/z.c:1:1: src/x.c, 12:30:10
      |
      | src/x.c:99:1: \u00fcber"))

(def translated
  (text "
      | doc/a.ldoc:12:3: error: no z
      |   --> doc/a.ldoc:16:3
      | doc/a.ldoc:5: and (doc/a.ldoc:7:1)
      | cinch: doc/a.ldoc: 7:16: expected
      | cinch: 12:3: bad (it) (in doc/a.ldoc)
      | cinch: 3:5: bad (in src/z.c)
      | src/z.c:1:1: src/x.c, 12:30:10
      |
      | src/x.c:99:1: \u00fcber"))

(both "messages" "p" (str messages "\n") (str translated "\n") 0)
(check "a last line without an end" translated (first (run "p" messages program "map")))
(check "text that isn't UTF-8" [1 255 58 10]
       (let [input (byte-array [1 255 58 10])]
         (map #(bit-and % 255) (:out (p/sh {:dir (at "p") :in input :out :bytes} program "map")))))

(both "from another directory" "p/src" (text "
    | x.c:3:5: z
    | ./y.c:1:2: y
    | src/x.c:3
    ")
      (text "
          | ../doc/a.ldoc:12:3: z
          | ../doc/a.ldoc:20:2: y
          | src/x.c:3
          ") 0)
(both "a full path" "p" (str (fs/canonicalize (at "p/src/x.c")) ":3:5: z\n") "doc/a.ldoc:12:3: z\n" 0)

(write-file "p/src/x.c" "int changed;\n")
(both "a file that was changed" "p" (text "
    | src/x.c:1: x
    | src/x.c:1: x
    | src/y.c:1: y
    ")
      (text "
          | src/x.c:1: x
          | src/x.c:1: x
          | doc/a.ldoc:20: y
          ") 1)

(let [long-line (apply str (repeat 200000 "x"))
      input (str long-line "\n" (apply str (repeat 5000 "src/y.c:1:1: y\n")))]
  (check "a lot of input" (str/replace input "src/y.c:1:1" "doc/a.ldoc:20:1")
         (first (run "p" input program "map"))))

(both "outside of a project" "." "p/src/y.c:1: y\n" "p/src/y.c:1: y\n" 1)

(fs/delete-tree workspace)
(finish)
