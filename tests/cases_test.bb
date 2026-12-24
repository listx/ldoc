#!/usr/bin/env bb
(require '[babashka.fs :as fs]
         '[babashka.process :as p]
         '[clojure.string :as str])

(def recording? (some #{"--record"} *command-line-args*))
(def wanted (remove #{"--record"} *command-line-args*))
(def program (str (fs/absolutize (or (System/getenv "LDOC") "build/ldoc"))))

(defn split-at-marks [mark lines]
  (loop [lines lines parts []]
    (if-let [[line & more] (seq lines)]
      (if (str/starts-with? line mark)
        (let [[body others] (split-with #(not (str/starts-with? % mark)) more)]
          (recur others (conj parts {:title (subs line (count mark)) :body (vec body)})))
        (recur more parts))
      parts)))

(defn read-step [{:keys [title body]}]
  (let [[kind text] (str/split title #" " 2)]
    (case kind
      "file" {:kind :file :text text :body body}
      "run" {:kind :run :text text :body (vec (remove #{""} body))})))

(defn read-cases [file]
  (for [{:keys [title body]} (split-at-marks "@@ case " (str/split-lines (slurp file)))]
    {:name title :file file :steps (mapv read-step (split-at-marks "@@ " body))}))

(defn text-of [bytes]
  (str (.decode (.newDecoder java.nio.charset.StandardCharsets/UTF_8) (java.nio.ByteBuffer/wrap bytes))))

(defn marked [mark text]
  (let [lines (str/split text #"\n" -1)
        show (fn [line] (if (= line "") mark (str mark " " line)))]
    (concat (map show (butlast lines))
            (when (not= "" (last lines)) [(show (last lines)) (str mark "...")]))))

(defn run-command [dir command]
  (let [path (str dir "/bin:" (System/getenv "PATH"))
        {:keys [exit out err]} (p/sh {:dir (str dir "/project") :out :bytes :err :bytes
                                      :extra-env {"PATH" path "LC_ALL" "C"}}
                                     "timeout" "20" "sh" "-c" command)]
    (vec (concat (marked "|" (text-of out)) (marked "!" (text-of err))
                 (when-not (zero? exit) [(str "= " exit)])))))

(defn run-step [dir {:keys [kind text body] :as step}]
  (case kind
    :file (let [path (str dir "/project/" text)]
            (fs/create-dirs (fs/parent path))
            (spit path (apply str (map #(str % "\n") body)))
            (assoc step :got body))
    :run (assoc step :got (run-command dir text))))

(defn run-case [{:keys [steps] :as c}]
  (let [dir (str (fs/create-temp-dir {:prefix "ldoc-case-"}))]
    (fs/create-dirs (str dir "/bin"))
    (fs/create-dirs (str dir "/project"))
    (spit (str dir "/project/ldoc.toml") "")
    (fs/create-sym-link (str dir "/bin/ldoc") program)
    (try (assoc c :steps (mapv #(run-step dir %) steps))
         (finally (fs/delete-tree dir)))))

(defn failure [{:keys [name file steps]}]
  (when-let [{:keys [text body got]} (first (filter #(not= (:body %) (:got %)) steps))]
    (str "FAILED: " file ", " name "\n$ " text "\nwanted:\n" (str/join "\n" body) "\ngot:\n" (str/join "\n" got) "\n")))

(defn show-case [{:keys [name steps]}]
  (str/join "\n" (cons (str "@@ case " name)
                       (mapcat (fn [{:keys [kind text got]}] (cons (str "@@ " (clojure.core/name kind) " " text) got)) steps))))

(defn record [results]
  (doseq [[file cs] (group-by :file results)]
    (spit file (str (str/join "\n\n" (map show-case cs)) "\n"))))

(defn in-parallel [f xs]
  (let [pool (java.util.concurrent.Executors/newFixedThreadPool (.availableProcessors (Runtime/getRuntime)))
        futures (.invokeAll pool (mapv (fn [x] #(f x)) xs))]
    (.shutdown pool)
    (mapv deref futures)))

(let [files (filter (fn [f] (or (empty? wanted) (some #(str/includes? f %) wanted))) (sort (map str (fs/glob "cases" "*.txt"))))
      results (in-parallel run-case (mapcat read-cases files))
      failures (keep failure results)]
  (if recording?
    (record results)
    (run! println (take 10 failures)))
  (println (count results) "cases," (count failures) (if recording? "changed" "failed"))
  (System/exit (if (or recording? (and (seq results) (empty? failures))) 0 1)))
