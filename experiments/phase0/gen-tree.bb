#!/usr/bin/env bb
;; Make DIR/src/dNN/fNNNNN.ldoc: N files, log-normal sizes, ~50 MB total.
;; Also make DIR/out/dNN/ for the write test.
;;
;; Usage: gen-tree.bb DIR N TEXT
;;
;; TEXT is a file to cut the contents from.
(require '[babashka.fs :as fs])

(let [[root n text] *command-line-args*
      n (parse-long n)
      rng (java.util.Random. 7)
      src (fs/read-all-bytes text)
      raw (vec (repeatedly n #(max 200 (long (Math/exp (+ 8.2 (* 0.9 (.nextGaussian rng))))))))
      scale (/ (* 50.0 1024 1024) (reduce + raw))
      sizes (mapv #(long (* scale %)) raw)]
  (doseq [k (range 100) d ["src" "out"]]
    (fs/create-dirs (fs/path root d (format "d%02d" k))))
  (doseq [[i size] (map-indexed vector sizes)]
    (let [off (.nextInt rng (- (alength src) size))]
      (fs/write-bytes (fs/path root "src" (format "d%02d" (mod i 100)) (format "f%05d.ldoc" i))
                      (java.util.Arrays/copyOfRange src off (+ off size)))))
  (println "files" n "bytes" (reduce + sizes)
           "min" (apply min sizes) "max" (apply max sizes)))
