#!/usr/bin/env bb
(require '[babashka.fs :as fs]
         '[babashka.process :as p]
         '[clojure.string :as str])

(defn examples [grammar]
  (for [chunk (rest (str/split grammar #"(?m)^\.code txt name=(?=ex:)"))
        :let [[opener text] (str/split chunk #"\n" 2)
              name (re-find #"^\S+" opener)
              end (or (second (re-find #" end=(\S+)" opener)) "code")
              body (subs text 0 (str/index-of text (str "\n.end " end "\n")))
              [input output] (str/split body #"\n--->\n")]]
    {:name name :input (str input "\n") :want (str/split-lines output)}))

(defn error-line? [line]
  (str/starts-with? line "error "))

(defn comparable [lines]
  (concat (remove error-line? lines)
          (sort (map #(re-find #"^error \d+" %) (filter error-line? lines)))))

(def program (or (System/getenv "LDOC") "build/ldoc"))

(defn outlines [files]
  (let [{:keys [exit out]} (p/sh (into ["timeout" "20" program "outline"] files))]
    (when-not (zero? exit)
      (println "ldoc outline: exit status" exit))
    (into {} (for [part (rest (str/split (str "\n" out) #"\n=== "))
                   :let [[file & lines] (str/split-lines part)]]
               [file lines]))))

(let [dir (str (fs/create-temp-dir {:prefix "ldoc-grammar"}))
      tests (vec (for [{:keys [name input] :as example} (examples (slurp "design/grammar.ldoc"))
                       :let [file (str dir "/" (subs name 3) ".ldoc")]]
                   (do (spit file input)
                       (assoc example :file file))))
      got (outlines (map :file tests))
      wrong (filter #(not= (comparable (:want %)) (comparable (got (:file %)))) tests)]
  (doseq [{:keys [name file want]} wrong]
    (println (str "FAILED: " name "\nwanted:\n" (str/join "\n" want)
                  "\ngot:\n" (str/join "\n" (got file)))))
  (fs/delete-tree dir)
  (println (count tests) "examples," (count wrong) "failed")
  (System/exit (if (and (seq tests) (empty? wrong)) 0 1)))
