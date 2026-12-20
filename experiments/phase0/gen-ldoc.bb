#!/usr/bin/env bb
;; Generate a deterministic ldoc-shaped file of about N bytes.
;;
;; Usage: gen-ldoc.bb OUT [BYTES]
;;
;; The mix: headings every few dozen lines, paragraphs of wrapped prose with
;; some non-ASCII words, list items, and code chunks (.code ... .end) that
;; sometimes contain lines starting with '=' (which must not count as
;; headings).
(require '[clojure.string :as str])

(def words
  (str/split (str "the a of to in is that we for on with as it by this be are from "
                  "parser section chunk tangle weave heading block link file name "
                  "build cache output input source line byte scan table figure "
                  "document environment verbatim directive list item paragraph")
             #" "))
(def unicode ["café" "naïve" "über" "日本語" "Ωmega" "—" "π" "résumé"])

;; java.util.Random gives the same sequence for a seed on every machine.
(def rng (java.util.Random. 42))
(defn between [lo hi] (+ lo (.nextInt rng (inc (- hi lo)))))
(defn chance [p] (< (.nextDouble rng) p))
(defn pick [xs] (nth xs (.nextInt rng (count xs))))
(defn times [n f] (vec (repeatedly n f)))

(defn sentence []
  (let [ws (times (between 6 16) #(if (chance 0.02) (pick unicode) (pick words)))]
    (str (str/capitalize (str/join " " ws)) ".")))

(defn prose [n] (str/join " " (times n sentence)))

(defn wrap [text width]
  (loop [[w & more] (str/split text #" ") line nil lines []]
    (cond
      (nil? w) (conj lines line)
      (nil? line) (recur more w lines)
      (> (+ (count line) (count w) 1) width) (recur more w (conj lines line))
      :else (recur more (str line " " w) lines))))

(defn heading [n]
  [(str (apply str (repeat (between 2 4) "=")) " Section " n)
   (format ".id %022d" n)])

(defn code-line [i]
  (if (chance 0.03)
    (str "== not a heading " i)
    (str (apply str (repeat (between 0 3) "    "))
         (format "let x%d = compute(%d, \"%s\");" i i (pick words)))))

(defn code-chunk [n]
  (concat [".code rust" (format " [name f%d]" n)]
          (mapv code-line (range (between 5 40)))
          [".end"]))

(defn list-item []
  (let [[l & more] (wrap (prose 2) 74)]
    (cons (str "  - " l) (map #(str "    " %) more))))

(defn cell [n]
  (cond
    (zero? (mod n 12)) (heading n)
    (chance 0.25) (code-chunk n)
    (chance 0.2) (list-item)
    :else (wrap (prose (between 2 6)) 76)))

(let [[out n] *command-line-args*
      target (if n (parse-long n) (* 5 1024 1024))
      sb (StringBuilder. "= Generated document\n.id 3fK9aLm2QxZ8vR1tB7nYc0\n")]
  (loop [n 1 size 0]
    (when (< size target)
      (let [text (str "\n" (str/join "\n" (cell n)) "\n")]
        (.append sb text)
        (recur (inc n) (+ size (count (.getBytes text "UTF-8")))))))
  (spit out (str sb)))
