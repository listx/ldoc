#!/usr/bin/env bb
;; Phase 0 in Cinch: build and run the three experiments.
;;
;; Usage: experiments/phase0/run.bb OUT
;;
;; OUT is a scratch directory outside the repository. It receives the
;; generated inputs (a 5 MB ldoc file, a 10k-file tree), the binaries, and
;; the wasm page. Run it from the repository root, inside its direnv
;; environment, which supplies cinch, clang and wasm-ld. Babashka itself has
;; to be on the PATH already. Node comes from nixpkgs. The results are
;; recorded in ldoc-design-cinch.org.
(require '[babashka.fs :as fs]
         '[babashka.process :as p]
         '[clojure.string :as str])

(def out
  (str (fs/absolutize (or (first *command-line-args*)
                          (do (println "usage: run.bb OUT") (System/exit 1))))))
(def cinch-root (str (fs/path (fs/home) "prog/cinch")))

(defn in-out [& parts] (str (apply fs/path out parts)))
(defn here [& parts] (str (apply fs/path out "src" parts)))

;; The prebuilt base artifact blocks inlining of the standard library and
;; triggers a codegen bug, so build the standard library into each program.
(def env {"CINCH_BASE_ARTIFACT" "0"})

;; Both throw if the command fails.
(defn run [opts & args]
  (apply p/shell (update opts :extra-env #(merge env %)) args))
(defn output [opts & args]
  (:out (apply run (assoc opts :out :string) args)))

(defn fresh-copy [from to]
  (fs/delete-tree to)
  (fs/copy-tree from to))

(defn timings
  "The \"key_ns value\" fields that a program printed, in order."
  [text]
  (for [[k v] (partition 2 (str/split (str/trim text) #"\s+"))
        :when (str/ends-with? k "_ns")]
    [(str/replace k #"_ns$" "") (parse-long v)]))

(defn median
  "Medians of 5 runs after 1 warmup, for each timing."
  [opts & args]
  (let [once #(timings (apply output opts args))
        _ (once)
        runs (vec (repeatedly 5 once))]
    (str/join " " (for [k (map first (first runs))]
                    (let [ns (sort (map #(get (into {} %) k) runs))]
                      (format "%s %.2fms" k (/ (nth ns 2) 1e6)))))))

(defn inputs []
  (println "== inputs")
  (when-not (fs/exists? (in-out "in5.ldoc"))
    (run {} "bb" (here "gen-ldoc.bb") (in-out "in5.ldoc")))
  (when-not (fs/exists? (in-out "tree/src"))
    (run {} "bb" (here "gen-tree.bb") (in-out "tree") "10000" (in-out "in5.ldoc")))
  (run {} "bb" (here "ref-scan.bb") (in-out "in5.ldoc")))

(defn builds []
  (println "== builds")
  (doseq [prog ["scan" "scan-lines" "var" "fsbench"]]
    (run {} "cinch" "build" "--opt-level" "3" (here (str prog ".cinch")) "-o" (in-out prog)))
  (run {} "clang" "-O3" "-o" (in-out "scan-c") (here "scan.c"))
  (run {} "clang" "-O2" "-pthread" "-o" (in-out "fsbench-c") (here "fsbench.c")))

(defn experiment-1 []
  (println "== experiment 1: scan 5 MB on one thread")
  (let [input (in-out "in5.ldoc")]
    (print (output {} (in-out "scan") input "20"))
    (println "C:    " (median {} (in-out "scan-c") input "20"))
    (println "Cinch:" (median {} (in-out "scan") input "20"))
    (println "Cinch with text/scan:" (median {} (in-out "scan-lines") input "20"))
    (println "Cinch loop variants:" (median {} (in-out "var") input))))

(defn experiment-2 []
  (println "== experiment 2: 10k files")
  (doseq [t ["1" "2" "4" "8"]]
    (println (str "C     t=" t ":") (median {} (in-out "fsbench-c") (in-out "tree") t))
    (println (str "Cinch t=" t ":")
             (median {:extra-env {"CINCH_THREADS" t}} (in-out "fsbench") (in-out "tree") t))))

(defn wasm-stdlib
  "The current standard library doesn't build for wasm32: effect/fs needs
  sys-rename, which prim/sys/portable lacks. Make a copy with a stub that
  always fails (the experiment never renames anything)."
  [dir]
  (fresh-copy (fs/path cinch-root "packages/stdlib") dir)
  (let [file (str (fs/path dir "prim/sys/portable.cinch"))
        text (slurp file)
        exports "export sys-lseek, sys-seek-set, sys-seek-end\n"]
    (assert (str/includes? text exports) "portable.cinch changed its exports")
    (spit file (str (str/replace text exports (str (str/trimr exports) ", sys-rename\n"))
                    "\nsys-rename: String -> String -> [IO] Result SysError Unit"
                    "\nsys-rename old new = Err SysIoError\n"))))

(defn experiment-3 []
  (println "== experiment 3: tabs in the browser")
  (let [target "wasm32-unknown-unknown"
        stdlib (in-out "stdlib-wasm")
        wasm (in-out "tabs/tabs.wasm")]
    (wasm-stdlib stdlib)
    (run {} "cargo" "build" "--locked" "--release" "--quiet" "--target" target
         "--manifest-path" (str (fs/path cinch-root "seed/runtime/Cargo.toml"))
         "--target-dir" (in-out "rt-wasm"))
    (fs/create-dirs (in-out "tabs"))
    (run {:extra-env {"CINCH_STDLIB" stdlib}}
         "cinch" "emit-ir" "--target" target (here "tabs/tabs.cinch") "-o" (in-out "tabs/tabs.ll"))
    ;; Nix's clang wrapper adds hardening flags that wasm32 rejects.
    (run {:extra-env {"NIX_HARDENING_ENABLE" ""}}
         "clang" (str "--target=" target) "-Qunused-arguments" "-O2"
         "-c" (in-out "tabs/tabs.ll") "-o" (in-out "tabs/tabs.o"))
    (run {} "wasm-ld" "--no-entry" "--export-memory" "--allow-undefined" "--strip-all" "--gc-sections"
         "--export=tabs_init" "--export=tabs_click" (in-out "tabs/tabs.o")
         (in-out "rt-wasm" target "release/libcinchruntime.a") "-o" wasm)
    (println "tabs.wasm:" (fs/size wasm) "bytes,"
             (alength ^bytes (:out (run {:out :bytes} "gzip" "-9" "-c" wasm))) "gzipped")
    (doseq [f ["tabs.mjs" "test.mjs"]]
      (fs/copy (here "tabs" f) (in-out "tabs" f) {:replace-existing true}))
    (spit (in-out "tabs/index.html")
          (str/replace (slurp (here "tabs/page.html.in")) "@WASM_BASE64@"
                       (.encodeToString (java.util.Base64/getEncoder) (fs/read-all-bytes wasm))))
    (run {} "nix" "shell" "nixpkgs#nodejs" "-c" "node" (in-out "tabs/test.mjs"))
    (println "To see the page: serve" (in-out "tabs") "over HTTP and open index.html.")))

(fs/create-dirs out)
;; cinch writes build/ next to each source file, so build from a copy.
(fresh-copy (fs/parent (fs/absolutize *file*)) (here))
(println "Cinch commit:" (str/trim (output {} "git" "-C" cinch-root "rev-parse" "HEAD")))
(inputs)
(builds)
(experiment-1)
(experiment-2)
(experiment-3)
