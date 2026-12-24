#!/usr/bin/env bb
(require '[babashka.fs :as fs]
         '[babashka.process :as p]
         '[clojure.string :as str])

(def out-dir "build/tests")

(def compiler (or (System/getenv "CINCH") "cinch"))

(def jobs (max 1 (quot (* 2 (.availableProcessors (Runtime/getRuntime))) 3)))

(defn sources []
  (concat ["package.toml"] (fs/glob "src" "**.cinch") (fs/glob "tests" "**.cinch")))

(defn fresh? [binary]
  (and (fs/exists? binary)
       (every? #(neg? (compare (fs/last-modified-time %) (fs/last-modified-time binary)))
               (cons (fs/which compiler) (sources)))))

(defn sh [& args]
  (p/sh args {:err :out :extra-env {"CINCH_BASE_ARTIFACT" "0"}}))

(defn compile-test [source]
  (let [binary (str out-dir "/" (fs/strip-ext (fs/file-name source)))]
    (if (fresh? binary)
      {:command [binary]}
      (let [result (sh "timeout" "300" compiler "build" source "-o" binary)]
        (if (zero? (:exit result))
          {:command [binary]}
          {:failure (:out result)})))))

(defn run-test [source]
  (let [{:keys [command failure]} (if (str/ends-with? source ".bb")
                                    {:command ["bb" source]}
                                    (compile-test source))
        result (if failure
                 {:exit 1 :out failure}
                 (apply sh "timeout" "120" command))]
    (assoc result :source source)))

(defn report [{:keys [source exit out]}]
  (println (if (zero? exit) "ok    " "FAILED") source "-" (last (str/split-lines out)))
  (when-not (zero? exit)
    (println out)))

(defn in-parallel [f xs]
  (let [pool (java.util.concurrent.Executors/newFixedThreadPool jobs)
        futures (.invokeAll pool (mapv (fn [x] #(f x)) xs))]
    (.shutdown pool)
    (mapv deref futures)))

(let [wanted *command-line-args*
      tests (->> (concat (fs/glob "tests" "*_test.cinch") (fs/glob "tests" "*_test.bb"))
                 (map str)
                 (filter (fn [t] (or (empty? wanted) (some #(str/includes? t %) wanted))))
                 sort)]
  (fs/create-dirs out-dir)
  (let [results (in-parallel run-test tests)]
    (run! report results)
    (System/exit (if (and (seq results) (every? (comp zero? :exit) results)) 0 1))))
