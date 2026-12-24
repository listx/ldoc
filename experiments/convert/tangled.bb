#!/usr/bin/env bb
;; bb tangled.bb LILAC-DIR LDOC-DIR
;;
;; Compares the files that Lilac tangled with those that ldoc tangled from the converted
;; documents. ldoc removes the comment around a line label if nothing else is in it, and
;; Lilac leaves it there. Such lines are counted, and every other difference is printed.
(require '[babashka.fs :as fs]
         '[clojure.string :as str])

(def empty-comment #"\s*(?://|#|--|;;?|%|/\*\s*\*/|<!--\s*-->|\{-\s*-\}|\(\*\s*\*\))$")

(defn files [dir]
  (into (sorted-map)
        (for [f (fs/glob dir "**" {:hidden true}) :when (fs/regular-file? f)]
          [(str (fs/relativize dir f)) f])))

(defn text [f] (String. (fs/read-all-bytes f) "ISO-8859-1"))

(defn compare-lines [old new]
  (let [olds (str/split old #"\n" -1) news (str/split new #"\n" -1)
        pairs (map vector (concat olds (repeat nil)) (concat news (repeat nil)))
        differ (remove (fn [[a b]] (= a b)) (take (max (count olds) (count news)) pairs))
        comment? (fn [[a b]] (and a b (= b (str/replace a empty-comment ""))))]
    {:comments (count (filter comment? differ)) :others (remove comment? differ)}))

(let [[old new] *command-line-args*
      olds (files old) news (into {} (remove #(str/starts-with? (key %) ".ldoc/") (files new)))
      results (for [[path f] olds :when (news path)]
                (assoc (compare-lines (text f) (text (news path)))
                       :path path :same (= (text f) (text (news path)))
                       :x (= (fs/executable? f) (fs/executable? (news path)))))
      missing (remove news (keys olds))
      wrong (filter #(seq (:others %)) results)]
  (doseq [path missing] (println "MISSING" path))
  (doseq [path (remove olds (keys news))] (println "EXTRA" path))
  (doseq [{:keys [path others]} wrong]
    (println "DIFFERENT" path)
    (doseq [[a b] (take 3 others)] (println "  lilac:" (pr-str a) "\n  ldoc: " (pr-str b))))
  (doseq [r results :when (not (:x r))] (println "MODE" (:path r)))
  (println (count olds) "files from Lilac," (count (filter :same results)) "the same byte for byte,"
           (count (filter #(and (not (:same %)) (empty? (:others %))) results))
           "the same except for" (reduce + (map :comments results)) "empty comments,"
           (+ (count missing) (count wrong)) "different"))
