#!/usr/bin/env bb
;; The same scan as scan.cinch, written separately to check its counts.
;;
;; Usage: ref-scan.bb FILE
(require '[babashka.fs :as fs] '[clojure.string :as str])

;; ISO-8859-1 maps each byte to one character, so indexes are byte offsets.
(let [data (String. ^bytes (fs/read-all-bytes (first *command-line-args*)) "ISO-8859-1")
      n (count data)]
  (loop [pos 0 verbatim false lines 0 sections 0 checksum 0]
    (if (>= pos n)
      (println "lines" lines "sections" sections "checksum" checksum)
      (let [nl (.indexOf data "\n" (int pos))
            eol (if (neg? nl) n nl)
            line (subs data pos eol)
            next (inc eol)
            lines (inc lines)]
        (cond
          verbatim (recur next (not (str/starts-with? line ".end")) lines sections checksum)
          (str/starts-with? line "=") (recur next false lines (inc sections) (+ checksum pos))
          :else (recur next
                       (or (str/starts-with? line ".code") (str/starts-with? line ".math"))
                       lines sections checksum))))))
