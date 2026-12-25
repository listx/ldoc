#!/usr/bin/env bb
(require '[babashka.fs :as fs]
         '[clojure.string :as str])
(load-file "tests/check.bb")

(check "a text that ends with a newline" (str "= Title\n" "\n" "  - an item\n")
  (text "
    | = Title
    |
    |   - {what}
    " {:what "an item"}))

(check "a text that doesn't" (str "| a |\n" "| b |")
  (text "
    | | a |
    | | b |"))

(def escaped-newline #"(?:\\r)?\\n")

(defn squeezed? [string]
  (and (< 1 (count (remove str/blank? (str/split string escaped-newline))))
       (not (re-find #"\\r|\\u0000" string))))

(doseq [file (sort (map str (fs/glob "tests" "*.{bb,cinch}")))]
  (check (str file " has no text with several lines on one line") []
    (for [[i line] (map-indexed vector (fs/read-all-lines file))
          [_ string] (re-seq #"(?<![#\\])\"((?:[^\"\\]|\\.)*)\"" line)
          :when (squeezed? string)]
      (str "line " (inc i) ": " string))))

(finish)
