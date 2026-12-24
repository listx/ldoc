#!/usr/bin/env bb
(require '[babashka.fs :as fs]
         '[babashka.process :as p]
         '[clojure.string :as str])

(def program (str (fs/absolutize (or (System/getenv "LDOC") "build/ldoc"))))

(def script (str (fs/absolutize "tools/ldoc-map.bb")))

(def workspace (str (fs/create-temp-dir {:prefix "ldoc-map"})))

(def failures (atom 0))

(defn check [what want got]
  (when-not (= want got)
    (swap! failures inc)
    (println "FAILED:" what "\nwanted:" (pr-str want) "\ngot:   " (pr-str got))))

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
(write-file "p/doc/a.ldoc" (str "= Title\n.id 3fK9aLm2QxZ8vR1tB7nYc0\n\n"
                                ".code c file=src/x.c\nint x;\n  <<greet>>\ncall(<<args>>, 3);\n.end code\n\n"
                                ".code c name=greet\nif (y)\n  z();\n.end code\n\n"
                                ".code c name=args\n1 + 2\n.end code\n\n"
                                ".code c file=src/y.c\nint y;\n.end code\n"))

(both "without a map" "p" "src/x.c:1:1: x\n" "src/x.c:1:1: x\n" 1)
(p/sh {:dir (at "p")} program "tangle")

(def messages
  (str "src/x.c:3:5: error: no z\n"
       "  --> src/x.c:4:8\n"
       "src/x.c:1: and (src/x.c:4:1)\n"
       "cinch: src/x.c: 4:13: expected\n"
       "cinch: 3:5: bad (it) (in src/x.c)\n"
       "cinch: 3:5: bad (in src/z.c)\n"
       "src/z.c:1:1: src/x.c, 12:30:10\n"
       "\n"
       "src/x.c:99:1: \u00fcber"))

(def translated
  (str "doc/a.ldoc:12:3: error: no z\n"
       "  --> doc/a.ldoc:16:3\n"
       "doc/a.ldoc:5: and (doc/a.ldoc:7:1)\n"
       "cinch: doc/a.ldoc: 7:16: expected\n"
       "cinch: 12:3: bad (it) (in doc/a.ldoc)\n"
       "cinch: 3:5: bad (in src/z.c)\n"
       "src/z.c:1:1: src/x.c, 12:30:10\n"
       "\n"
       "src/x.c:99:1: \u00fcber"))

(both "messages" "p" (str messages "\n") (str translated "\n") 0)
(check "a last line without an end" translated (first (run "p" messages program "map")))
(check "text that isn't UTF-8" [1 255 58 10]
       (let [input (byte-array [1 255 58 10])]
         (map #(bit-and % 255) (:out (p/sh {:dir (at "p") :in input :out :bytes} program "map")))))

(both "from another directory" "p/src" "x.c:3:5: z\n./y.c:1:2: y\nsrc/x.c:3\n"
      "../doc/a.ldoc:12:3: z\n../doc/a.ldoc:20:2: y\nsrc/x.c:3\n" 0)
(both "a full path" "p" (str (fs/canonicalize (at "p/src/x.c")) ":3:5: z\n") "doc/a.ldoc:12:3: z\n" 0)

(write-file "p/src/x.c" "int changed;\n")
(both "a file that was changed" "p" "src/x.c:1: x\nsrc/x.c:1: x\nsrc/y.c:1: y\n"
      "src/x.c:1: x\nsrc/x.c:1: x\ndoc/a.ldoc:20: y\n" 1)

(let [long-line (apply str (repeat 200000 "x"))
      input (str long-line "\n" (apply str (repeat 5000 "src/y.c:1:1: y\n")))]
  (check "a lot of input" (str/replace input "src/y.c:1:1" "doc/a.ldoc:20:1")
         (first (run "p" input program "map"))))

(both "outside of a project" "." "p/src/y.c:1: y\n" "p/src/y.c:1: y\n" 1)

(fs/delete-tree workspace)
(when (pos? @failures)
  (println @failures "failed")
  (System/exit 1))
