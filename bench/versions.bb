#!/usr/bin/env bb
;; Usage: bb bench/versions.bb [PART...]
;; The parts are sizes, kinds and threads. CINCH_LDOC and RUST_LDOC can name other programs.
(require '[babashka.fs :as fs]
         '[babashka.process :as p]
         '[cheshire.core :as json]
         '[clojure.string :as str])
(load-file (str (fs/path (fs/parent *file*) "kinds.bb")))

(def programs
  (into (sorted-map)
    (for [[version variable default] [["Cinch" "CINCH_LDOC" "build/ldoc"]
                                      ["Rust" "RUST_LDOC" "build/rust/release/ldoc"]]]
      [version (str (fs/absolutize (or (System/getenv variable) default)))])))

(def all-threads (.availableProcessors (Runtime/getRuntime)))

(def steps
  [["first" "tangle"] ["first" "weave"] ["again" "check"] ["again" "tangle"] ["again" "weave"]])

(defn run [program dir command threads]
  (let [start (System/nanoTime)
        env {"LDOC_TIMINGS" "1" "CINCH_THREADS" (str threads)}
        {:keys [exit err]} (p/sh {:dir dir :extra-env env} program command)
        total (/ (- (System/nanoTime) start) 1e6)
        times (keep #(re-matches #"(.+) (\d+) us" %) (str/split-lines err))]
    (when-not (zero? exit)
      (println err)
      (System/exit 1))
    (conj (mapv (fn [[_ pass us]] [pass (/ (parse-long us) 1e3)]) times) ["total" total])))

(defn median [xs] (nth (sort xs) (quot (count xs) 2)))

(defn clean [dir]
  (doseq [path ["src" "site" ".ldoc"]]
    (fs/delete-tree (fs/path dir path))))

(defn one-round [program dir threads]
  (clean dir)
  (into {}
    (for [[state command :as step] steps]
      [step (into {} (run program dir command threads))])))

(defn rounds
  "The rounds of each version. The first one is only for warming up."
  [dir threads]
  (let [round (fn [] (update-vals programs #(one-round % dir threads)))
        start (System/nanoTime)
        seconds #(/ (- (System/nanoTime) start) 1e9)]
    (round)
    (loop [done [(round)]]
      (if (or (<= 5 (count done)) (and (<= 3 (count done)) (< 10 (seconds))))
        done
        (recur (conj done (round)))))))

(defn outputs [program dir]
  (one-round program dir all-threads)
  (into {}
    (for [f (concat (fs/glob dir "{src,site}/**") [(fs/path dir ".ldoc" "tangle.map")])
          :when (fs/regular-file? f)]
      [(str (fs/relativize dir f)) (hash (slurp (str f)))])))

(defn memory
  "The most memory that the program needs for weaving, in MB."
  [program dir]
  (when-let [timer (some #(when (fs/exists? %) %) ["/usr/bin/time" "/run/current-system/sw/bin/time"])]
    (let [{:keys [err]} (p/sh {:dir dir} timer "-f" "%M" program "weave")]
      (/ (parse-long (last (str/split-lines err))) 1000.0))))

(defn summary [version threads all]
  (for [[state command :as step] steps
        :let [runs (map #(get-in % [version step]) all)]]
    {:version version :threads threads :state state :command command
     :runs (map #(get % "total") runs)
     :passes (into {} (for [pass (keys (first runs))] [pass (median (map #(get % pass) runs))]))}))

(defn measure [project write threads]
  (let [dir (str (fs/create-temp-dir {:prefix "ldoc-benchmark"}))]
    (try
      (write dir)
      (let [sources (fs/glob dir "**.ldoc")
            bytes (reduce + (map fs/size sources))
            found (update-vals programs #(outputs % dir))]
        (when-not (apply = (vals found))
          (println "The versions don't make the same files for" project)
          (System/exit 1))
        (let [used (update-vals programs #(memory % dir))
              rows (doall (for [n threads
                                :let [all (rounds dir n)]
                                version (keys programs)
                                row (summary version n all)]
                            row))]
          (println (format "%-16s %6d documents %7.1f MB" project (count sources) (/ bytes 1e6)))
          {:project project :documents (count sources) :bytes bytes
           :files (count (val (first found))) :memory used :rows rows}))
      (finally (fs/delete-tree dir)))))

(def sizes [1 10 100 1000 10000])

(def parts
  {"sizes" (fn [] (for [n sizes]
                    (measure (str n) #(write-project % n 5000) [1 all-threads])))
   "kinds" (fn [] (for [kind kinds]
                    (measure (:name kind) #(write-kind % 50 kind) [1 all-threads])))
   "threads" (fn [] [(measure "1000" #(write-project % 1000 5000)
                       (filter #(<= % all-threads) [1 2 4 6 8 12 16 24 32]))])})

(defn machine []
  {:processor (second (re-find #"model name\s*: (.*)" (:out (p/sh "cat" "/proc/cpuinfo"))))
   :threads all-threads
   :date (str (java.time.LocalDate/now))
   :commit (str/trim (:out (p/sh "git" "describe" "--always" "--exclude=*")))
   :programs (update-vals programs fs/size)})

(let [facts (machine)
      chosen (or (seq *command-line-args*) (keys parts))
      results (into {} (for [part chosen] [part (doall ((parts part)))]))
      dir "build/benchmark"]
  (fs/create-dirs dir)
  (spit (str dir "/results.json") (json/generate-string (assoc facts :parts results) {:pretty true}))
  (println "The results are in" (str dir "/results.json")))
