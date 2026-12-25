(require '[babashka.fs :as fs] '[clojure.string :as str])
(load-file (str (fs/path (fs/parent *file*) "workload.bb")))

(def kinds
  (for [file (sort (fs/glob (fs/path (fs/parent *file*) "kinds") "*.txt"))
        :let [kind (fs/strip-ext (fs/file-name file))]]
    {:name (str/replace kind "-" " ")
     :section (slurp (str file))
     :size (if (#{"nested-chunks" "short-sections"} kind) 10000 40000)}))

(defn fill
  "Replaces each {name} in a text with its value."
  [text values]
  (reduce-kv (fn [text k v] (str/replace text (str "{" (name k) "}") (str v))) text values))

(defn kind-document [section]
  (fn [documents size d]
    (let [other (fn [s k] (id (mod (+ (* 7919 d) (* 31 s) k) documents) 0))
          text (fn [s] (fill section {:s s :d d :id (id d s)
                                      :a (other s 1) :b (other s 2) :c (other s 3)}))
          title (fill "= Document {d}
.id {id}

" {:d d :id (id d 0)})]
      (loop [s 1, out title]
        (if (< size (count out)) out
          (recur (inc s) (str out (text s))))))))

(defn write-kind [dir documents {:keys [section size]}]
  (write-project dir documents size (kind-document section)))
